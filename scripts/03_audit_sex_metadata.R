# BIOL 212 Butterfly Research Lab
# Step 03: Audit sex metadata and image availability for all candidates.
# Run from the RStudio project root:
# source("scripts/03_audit_sex_metadata.R")
#
# Uses the same packages as Step 02. No specimen photographs are downloaded.
# Successful API responses are cached; rerun this script after an interruption.
# The original candidate CSV is not edited. Agreement is not proof of how
# sex was determined; in particular, do not infer sex from wing pigmentation.

for (pkg in c("httr", "jsonlite")) {
  if (!requireNamespace(pkg, quietly = TRUE)) {
    stop('Install the required packages: install.packages(c("httr", "jsonlite"))')
  }
}

output_dir <- "processed_data"
input <- file.path(output_dir, "candidate_specimens.csv")
if (!file.exists(input)) stop("Run Step 01 first: ", input)
candidates <- read.csv(input, colClasses = "character", na.strings = "",
                       stringsAsFactors = FALSE, check.names = FALSE)
required <- c("gbifID", "institutionCode", "catalogNumber",
              "sex_bceenet", "gbif_url")
if (!all(required %in% names(candidates))) stop("Unexpected candidate CSV columns.")
if (nrow(candidates) == 0L) stop("No candidate specimens.")
if (anyNA(candidates$gbifID) || any(!grepl("^[0-9]+$", candidates$gbifID)) ||
    anyDuplicated(candidates$gbifID)) stop("Invalid or duplicate GBIF IDs.")
if (any(!candidates$sex_bceenet %in% c("male", "female"))) {
  stop("Step 01 should supply only male/female BCEENET sex values.")
}

# Change this to TRUE only if you need to force a fresh query of every record.
# Otherwise all successfully cached responses are reused.
refresh_cache <- FALSE
delay_seconds <- 0.5
checkpoint_every <- 25L
max_consecutive_failures <- 10L
cache_dir <- file.path(output_dir, "gbif_metadata_cache")
dir.create(cache_dir, recursive = TRUE, showWarnings = FALSE)
if (!dir.exists(cache_dir)) stop("Cannot create metadata cache.")
if (refresh_cache) {
  unlink(list.files(cache_dir, pattern = "^[0-9]+_(occurrence|verbatim)[.]rds$",
                    full.names = TRUE))
}

agent <- httr::user_agent("Shepherd University BIOL 212 educational specimen metadata audit")
base_url <- "https://api.gbif.org/v1/occurrence/"

# Extract scalar metadata without modifying the original values.
field <- function(x, name) {
  if (!is.list(x)) return(NA_character_)
  value <- x[[name]]
  if (is.null(value) || !length(value)) return(NA_character_)
  value <- trimws(as.character(unlist(value, use.names = FALSE)))
  value <- unique(value[!is.na(value) & nzchar(value)])
  if (length(value)) paste(value, collapse = "; ") else NA_character_
}

# Same publisher-verbatim term extraction used in the successful pilot.
# Prefer original verbatimFields where present; retain raw text for review.
verbatim_sex <- function(data) {
  if (!is.list(data)) return(NA_character_)
  extract <- function(x) {
    terms <- unlist(x, recursive = TRUE, use.names = TRUE)
    if (is.null(names(terms))) return(NA_character_)
    hits <- grepl("(^|[./:])sex$", names(terms), ignore.case = TRUE)
    vals <- trimws(as.character(terms[hits]))
    vals <- unique(vals[!is.na(vals) & nzchar(vals)])
    if (length(vals)) paste(vals, collapse = "; ") else NA_character_
  }
  if (is.list(data$verbatimFields)) {
    original <- extract(data$verbatimFields)
    if (!is.na(original)) return(original)
  }
  extract(data)
}

# Only normalize explicit, unambiguous values. Do not infer from wing traits.
normalize_sex <- function(x) {
  if (length(x) != 1L || is.na(x)) return(NA_character_)
  value <- tolower(trimws(x))
  if (value %in% c("male", "m", "\u2642")) return("male")
  if (value %in% c("female", "f", "\u2640")) return("female")
  NA_character_
}
is_reported <- function(x) length(x) == 1L && !is.na(x) && nzchar(trimws(x))

# Classify conservatively; the presence of a matching label does not
# establish that the sex was assigned independently of pigmentation.
classify_sex <- function(bceenet, interpreted, original, complete) {
  a <- normalize_sex(interpreted)
  b <- normalize_sex(original)
  recognized <- unique(c(a, b)[!is.na(c(a, b))])
  if (any(recognized != bceenet)) return("conflict")
  if (!complete) return("metadata_incomplete")
  if ((is_reported(interpreted) && is.na(a)) ||
      (is_reported(original) && is.na(b))) return("unresolved_sex_value")
  if (length(recognized)) return("agreement")
  "no_publisher_sex"
}

# Local sanity checks: conflicts must never become agreements; blank
# and failed requests must remain distinguishable.
stopifnot(
  classify_sex("male", "Male", NA_character_, TRUE) == "agreement",
  classify_sex("female", NA_character_, "f", TRUE) == "agreement",
  classify_sex("male", "Female", "female", TRUE) == "conflict",
  classify_sex("male", "Male", "Female", TRUE) == "conflict",
  classify_sex("female", NA_character_, NA_character_, TRUE) == "no_publisher_sex",
  classify_sex("female", NA_character_, NA_character_, FALSE) == "metadata_incomplete",
  classify_sex("male", "Male", "unknown", TRUE) == "unresolved_sex_value",
  verbatim_sex(list(verbatimFields = list("http://rs.tdwg.org/dwc/terms/sex" = "male"))) == "male"
)

# A cache file is written only for a successful JSON response.
# HTTP errors and timeouts are never cached as missing metadata.
get_json <- function(id, kind) {
  cache <- file.path(cache_dir, paste0(id, "_", kind, ".rds"))
  if (file.exists(cache)) {
    saved <- tryCatch(readRDS(cache), error = function(e) NULL)
    if (is.list(saved) && !is.null(saved$data) &&
        isTRUE(saved$status == 200L)) {
      saved$cached <- TRUE
      return(saved)
    }
  }
  url <- paste0(base_url, id, if (kind == "verbatim") "/verbatim" else "")
  for (attempt in seq_len(2L)) {
    result <- tryCatch({
      res <- httr::GET(url, agent, httr::timeout(35))
      status <- httr::status_code(res)
      retry_after <- suppressWarnings(as.numeric(httr::headers(res)[["retry-after"]]))
      if (!length(retry_after)) retry_after <- NA_real_
      if (status != 200L) {
        list(data = NULL, status = status, error = paste("HTTP", status),
             retry_after = retry_after)
      } else {
        data <- jsonlite::fromJSON(httr::content(res, as = "text",
                                                 encoding = "UTF-8"),
                                  simplifyVector = FALSE)
        if (!is.list(data)) stop("Unexpected JSON response")
        list(data = data, status = status, error = NA_character_,
             retry_after = NA_real_)
      }
    }, error = function(e) list(data = NULL, status = NA_integer_,
                                 error = conditionMessage(e), retry_after = NA_real_))
    Sys.sleep(delay_seconds)
    if (!is.null(result$data)) {
      result$cached <- FALSE
      result$retrieved_utc <- format(Sys.time(), tz = "UTC", usetz = TRUE)
      temp <- tempfile(tmpdir = cache_dir)
      saveRDS(result, temp)
      if (file.exists(cache)) unlink(cache)
      if (!file.rename(temp, cache)) {
        unlink(temp)
        stop("Could not save metadata cache: ", cache)
      }
      return(result)
    }
    retryable <- is.na(result$status) || result$status %in% c(408L, 429L) ||
      (!is.na(result$status) && result$status >= 500L)
    if (!retryable || attempt == 2L) break
    wait_time <- if (is.na(result$retry_after)) {
      if (isTRUE(result$status == 429L)) 60 else 5
    } else max(5, result$retry_after)
    # If a server requests a long delay, stop rather than ignore it.
    if (wait_time > 120) break
    cat("  Temporary API problem; waiting", wait_time, "seconds before retry.\n")
    Sys.sleep(wait_time)
  }
  result$cached <- FALSE
  result$retrieved_utc <- NA_character_
  result
}

# Count distinct image URLs exposed by GBIF metadata; this does not
# establish that the image can be downloaded or is usable.
count_image_urls <- function(rec) {
  media <- rec$media
  if (!is.list(media) || !length(media)) return(0L)
  urls <- vapply(media, function(m) {
    url <- field(m, "identifier")
    type <- field(m, "type")
    format <- field(m, "format")
    type <- if (is.na(type)) "" else gsub("[^a-z]", "", tolower(type))
    format <- if (is.na(format)) "" else tolower(format)
    if (!is.na(url) && grepl("^https?://", url, ignore.case = TRUE) &&
        (type == "stillimage" || startsWith(format, "image/"))) url
    else NA_character_
  }, character(1))
  length(unique(urls[!is.na(urls)]))
}

# Preserve Step 01 data; append audit results.
audit <- candidates
new_character <- c("sex_gbif", "sex_verbatim", "sex_gbif_normalized",
                   "sex_verbatim_normalized", "occurrence_api_error",
                   "verbatim_api_error", "occurrence_retrieved_utc",
                   "verbatim_retrieved_utc", "publisher_reference",
                   "publisher_record_license", "publisher_catalog_number",
                   "publisher_institution_code", "publisher_recorded_by")
for (nm in new_character) audit[[nm]] <- NA_character_
audit$occurrence_api_status <- NA_integer_
audit$verbatim_api_status <- NA_integer_
audit$direct_images_available <- NA_integer_
audit$sex_audit_status <- "not_audited"
audit$sex_identification_method <- "not verified"

write_output <- function(data, name) {
  write.csv(data, file.path(output_dir, name), row.names = FALSE,
            na = "", fileEncoding = "UTF-8")
}

# 1. Query every candidate. Cache and checkpoint incrementally.
cat("Starting metadata audit of", nrow(audit), "candidate specimens.\n")
cat("No images will be downloaded. Completed API calls will be cached.\n")
consecutive_failures <- 0L
for (i in seq_len(nrow(audit))) {
  id <- audit$gbifID[i]
  occurrence <- get_json(id, "occurrence")
  # Respect rate limiting: do not immediately send another API request.
  rate_limited <- isTRUE(occurrence$status == 429L)
  verbatim <- if (rate_limited) {
    list(data = NULL, status = NA_integer_,
         error = "Not requested after HTTP 429", retrieved_utc = NA_character_)
  } else get_json(id, "verbatim")

  rec <- occurrence$data
  a <- field(rec, "sex")
  b <- verbatim_sex(verbatim$data)
  complete <- !is.null(rec) && !is.null(verbatim$data)
  audit$sex_gbif[i] <- a
  audit$sex_verbatim[i] <- b
  audit$sex_gbif_normalized[i] <- normalize_sex(a)
  audit$sex_verbatim_normalized[i] <- normalize_sex(b)
  audit$sex_audit_status[i] <- classify_sex(audit$sex_bceenet[i], a, b, complete)
  audit$occurrence_api_status[i] <- occurrence$status
  audit$verbatim_api_status[i] <- verbatim$status
  audit$occurrence_api_error[i] <- occurrence$error
  audit$verbatim_api_error[i] <- verbatim$error
  audit$occurrence_retrieved_utc[i] <- occurrence$retrieved_utc
  audit$verbatim_retrieved_utc[i] <- verbatim$retrieved_utc
  audit$direct_images_available[i] <- if (is.null(rec)) NA_integer_ else
    count_image_urls(rec)
  audit$publisher_reference[i] <- field(rec, "references")
  audit$publisher_record_license[i] <- field(rec, "license")
  audit$publisher_catalog_number[i] <- field(rec, "catalogNumber")
  audit$publisher_institution_code[i] <- field(rec, "institutionCode")
  audit$publisher_recorded_by[i] <- field(rec, "recordedBy")

  consecutive_failures <- if (complete) 0L else consecutive_failures + 1L
  if (i %% checkpoint_every == 0L || i == 1L || i == nrow(audit)) {
    write_output(audit, "sex_metadata_audit.csv")
    cat(sprintf("  %d / %d records checked | %d agreements | %d conflicts\n",
                i, nrow(audit), sum(audit$sex_audit_status == "agreement"),
                sum(audit$sex_audit_status == "conflict")))
  }
  if (rate_limited || isTRUE(verbatim$status == 429L) ||
      consecutive_failures >= max_consecutive_failures) {
    cat("\nAudit paused due to API rate limiting or repeated errors.\n")
    cat("Rerun later; successful requests are saved in the cache.\n")
    break
  }
}

# 2. Summarize, retaining not-yet-audited rows if a run was paused.
levels_status <- c("agreement", "no_publisher_sex", "conflict",
                   "unresolved_sex_value", "metadata_incomplete", "not_audited")
counts <- table(factor(audit$sex_audit_status, levels = levels_status),
                factor(audit$sex_bceenet, levels = c("male", "female")))
summary <- data.frame(status = rownames(counts),
                      male = as.integer(counts[, "male"]),
                      female = as.integer(counts[, "female"]))
summary$total <- summary$male + summary$female

museum <- audit$institutionCode
museum[is.na(museum) | !nzchar(museum)] <- "(unknown institution)"
museums <- sort(unique(museum))
# Long-format summary: one row per museum and audit status, both sexes.
by_museum <- do.call(rbind, lapply(museums, function(m) {
  do.call(rbind, lapply(levels_status, function(s) {
    idx <- museum == m & audit$sex_audit_status == s
    data.frame(institutionCode = m, status = s,
               male = sum(idx & audit$sex_bceenet == "male"),
               female = sum(idx & audit$sex_bceenet == "female"))
  }))
}))
by_museum$total <- by_museum$male + by_museum$female

# 3. Estimate upper-bound library capacity under two screening rules.
# Both require a direct image URL in GBIF, but not a downloaded/usable image.
# "agreement_plus_missing" is a scenario, NOT an inclusion decision:
# missing publisher sex still requires independent provenance review.
has_url <- !is.na(audit$direct_images_available) & audit$direct_images_available > 0L
has_males <- audit$sex_bceenet == "male"
has_females <- audit$sex_bceenet == "female"
scenarios <- list(
  agreement_only = "agreement",
  agreement_plus_missing = c("agreement", "no_publisher_sex")
)
capacity <- do.call(rbind, lapply(names(scenarios), function(s) {
  eligible <- has_url & audit$sex_audit_status %in% scenarios[[s]]
  do.call(rbind, lapply(museums, function(m) {
    selected <- museum == m & eligible
    males <- sum(selected & has_males)
    females <- sum(selected & has_females)
    data.frame(scenario = s, institutionCode = m, male = males,
               female = females, balanced_sets = min(males, females))
  }))
}))
capacity_total <- aggregate(cbind(male, female, balanced_sets) ~ scenario,
                            data = capacity, FUN = sum)

# 4. Write final instructor-only reports.
write_output(audit, "sex_metadata_audit.csv")
write_output(summary, "sex_audit_summary.csv")
write_output(by_museum, "sex_audit_by_museum.csv")
write_output(capacity, "sex_audit_capacity_by_museum.csv")
write_output(capacity_total, "sex_audit_capacity_total.csv")
write_output(audit[audit$sex_audit_status %in%
                     c("conflict", "unresolved_sex_value", "metadata_incomplete",
                       "not_audited"), , drop = FALSE],
             "sex_audit_review_required.csv")

cat("\nSEX METADATA AUDIT SUMMARY\n")
print(summary, row.names = FALSE)
cat("\nPOTENTIAL LIBRARY CAPACITY BY MUSEUM (direct image URL required)\n")
print(capacity, row.names = FALSE)
cat("\nTOTAL POTENTIAL WITHIN-MUSEUM BALANCED SETS\n")
print(capacity_total, row.names = FALSE)
cat("\nLibrary target: 275 sets (550 unique specimens).\n")
cat("Records with direct image URLs:", sum(has_url), "of", nrow(audit), "\n")
cat("Records not yet audited:", sum(audit$sex_audit_status == "not_audited"), "\n")
cat("Agreement is not independent sex verification.\n")
cat("Image quality, access, licensing and sex provenance still require review.\n")
cat("Reports and reusable GBIF metadata cache saved in processed_data/.\n")
