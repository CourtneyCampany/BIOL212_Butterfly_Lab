# BIOL 212 Butterfly Research Lab
# Step 02: Test GBIF image access and publisher-reported sex.
# Run from the RStudio project root, after Step 01.
# Install packages once if necessary:
# install.packages(c("httr", "jsonlite"))
#
# This pilot selects 8 specimens: 1 male and 1 female from each of
# NHMUK, MCZ, YPM and SDNHM. It does not change candidate_specimens.csv
# or establish that a specimen is eligible for the final study.

for (pkg in c("httr", "jsonlite")) {
  if (!requireNamespace(pkg, quietly = TRUE)) {
    stop('Install the required packages: install.packages(c("httr", "jsonlite"))')
  }
}

input <- file.path("processed_data", "candidate_specimens.csv")
if (!file.exists(input)) stop("Run Step 01 first: ", input)
candidates <- read.csv(input, colClasses = "character", na.strings = "",
                       stringsAsFactors = FALSE, check.names = FALSE)
required <- c("gbifID", "institutionCode", "catalogNumber", "sex_bceenet", "gbif_url")
if (!all(required %in% names(candidates))) stop("Unexpected candidate CSV columns.")
if (anyDuplicated(candidates$gbifID)) stop("Duplicate GBIF IDs in candidate CSV.")

pilot_dir <- file.path("specimen_images", "pilot")
dir.create(pilot_dir, showWarnings = FALSE, recursive = TRUE)
museums <- c("NHMUK", "MCZ", "YPM", "SDNHM")
max_images_per_specimen <- 3L
set.seed(2122027)

# 1. Choose randomly within each museum and BCEENET sex.
pilot <- do.call(rbind, lapply(museums, function(museum) {
  do.call(rbind, lapply(c("male", "female"), function(sex) {
    eligible <- candidates[which(candidates$institutionCode == museum &
                                   candidates$sex_bceenet == sex), , drop = FALSE]
    if (!nrow(eligible)) stop("No candidates for ", museum, " / ", sex)
    eligible[sample.int(nrow(eligible), 1L), , drop = FALSE]
  }))
}))
rownames(pilot) <- NULL
pilot$pilot_id <- sprintf("P%02d", seq_len(nrow(pilot)))

# 2. Helpers for public GBIF API requests and image downloads.
# Public single-record API: https://api.gbif.org/v1/occurrence/{gbifID}
# Original publisher metadata: https://api.gbif.org/v1/occurrence/{gbifID}/verbatim
agent <- httr::user_agent("Shepherd University BIOL 212 educational specimen pilot")
field <- function(x, name) {
  value <- x[[name]]
  if (is.null(value) || !length(value)) return(NA_character_)
  value <- as.character(unlist(value, use.names = FALSE))
  value <- trimws(value[!is.na(value)])
  value <- value[nzchar(value)]
  if (!length(value)) NA_character_ else paste(unique(value), collapse = "; ")
}
get_json <- function(url) {
  tryCatch({
    res <- httr::GET(url, agent, httr::timeout(45))
    status <- httr::status_code(res)
    if (status != 200L) return(list(data = NULL, status = status,
                                    error = paste("HTTP", status)))
    parsed <- jsonlite::fromJSON(httr::content(res, as = "text",
                                               encoding = "UTF-8"),
                                 simplifyVector = FALSE)
    list(data = parsed, status = status, error = NA_character_)
  }, error = function(e) list(data = NULL, status = NA_integer_,
                              error = conditionMessage(e)))
}

# Verbatim layouts may vary. Find the publisher's Darwin Core sex term,
# not a value inferred by our own script.
verbatim_sex <- function(data) {
  if (is.null(data)) return(NA_character_)
  terms <- unlist(data, recursive = TRUE, use.names = TRUE)
  if (is.null(names(terms))) return(NA_character_)
  hits <- grepl("(^|[./:])sex$", names(terms), ignore.case = TRUE)
  vals <- trimws(as.character(terms[hits]))
  vals <- unique(vals[!is.na(vals) & nzchar(vals)])
  if (length(vals)) paste(vals, collapse = "; ") else NA_character_
}

# Check actual file signatures rather than trusting URL extensions.
# This catches HTML error pages incorrectly returned with HTTP 200.
image_extension <- function(path) {
  b <- as.integer(readBin(path, what = "raw", n = 12L))
  starts <- function(sig) length(b) >= length(sig) &&
    all(b[seq_along(sig)] == sig)
  if (starts(c(255, 216, 255))) return("jpg")
  if (starts(c(137, 80, 78, 71, 13, 10, 26, 10))) return("png")
  if (starts(c(73, 73, 42, 0)) || starts(c(77, 77, 0, 42))) return("tif")
  if (starts(c(71, 73, 70, 56))) return("gif")
  if (length(b) >= 12 && starts(c(82, 73, 70, 70)) &&
      all(b[9:12] == c(87, 69, 66, 80))) return("webp")
  NA_character_
}

download_image <- function(url, stem) {
  tmp <- tempfile(tmpdir = pilot_dir)
  on.exit(unlink(tmp), add = TRUE)
  tryCatch({
    response <- httr::GET(url, agent, httr::timeout(90),
                          httr::write_disk(tmp, overwrite = TRUE))
    code <- httr::status_code(response)
    if (code != 200L) return(list(status = paste("HTTP", code),
                                  filename = NA_character_, bytes = NA_real_, format = NA_character_))
    ext <- image_extension(tmp)
    if (is.na(ext)) return(list(status = "unrecognized image signature",
                                filename = NA_character_, bytes = NA_real_, format = NA_character_))
    dest <- file.path(pilot_dir, paste0(stem, ".", ext))
    if (!file.copy(tmp, dest, overwrite = TRUE)) stop("Could not save image")
    list(status = "downloaded", filename = dest,
         bytes = file.info(dest)$size, format = ext)
  }, error = function(e) list(status = conditionMessage(e),
                              filename = NA_character_, bytes = NA_real_, format = NA_character_))
}

# 3. Retrieve the 8 records, their reported sex, and direct image URLs.
# Download at most three images per specimen, since records can include
# multiple views or labels. No automatic dorsal-view selection yet.
record_rows <- list()
image_rows <- list()
for (i in seq_len(nrow(pilot))) {
  p <- pilot[i, ]
  api <- paste0("https://api.gbif.org/v1/occurrence/", p$gbifID)
  cat("\nTesting", p$pilot_id, p$institutionCode, p$sex_bceenet, p$gbifID, "\n")
  occurrence <- get_json(api)
  Sys.sleep(0.5)
  verbatim <- get_json(paste0(api, "/verbatim"))
  Sys.sleep(0.5)
  
  rec <- occurrence$data
  interpreted <- field(rec, "sex")
  original <- verbatim_sex(verbatim$data)
  reported <- tolower(interpreted)
  comparison <- if (is.na(reported) || !reported %in% c("male", "female")) {
    "publisher sex not available or not binary"
  } else if (reported == p$sex_bceenet) {
    "matches BCEENET; identification method unverified"
  } else {
    "disagrees with BCEENET; review required"
  }
  media <- rec$media
  if (is.null(media)) media <- list()
  direct_images <- Filter(function(m) {
    url <- field(m, "identifier")
    type <- field(m, "type")
    format <- field(m, "format")
    type <- if (is.na(type)) "" else gsub("[^a-z]", "", tolower(type))
    format <- if (is.na(format)) "" else tolower(format)
    !is.na(url) && grepl("^https?://", url, ignore.case = TRUE) &&
      (type == "stillimage" || startsWith(format, "image/"))
  }, media)
  n_try <- min(length(direct_images), max_images_per_specimen)
  n_downloaded <- 0L
  if (n_try > 0) {
    for (j in seq_len(n_try)) {
      m <- direct_images[[j]]
      stem <- paste(p$pilot_id, p$institutionCode, p$gbifID,
                    sprintf("image%02d", j), sep = "_")
      download <- download_image(field(m, "identifier"), stem)
      if (identical(download$status, "downloaded")) n_downloaded <- n_downloaded + 1L
      image_rows[[length(image_rows) + 1L]] <- data.frame(
        pilot_id = p$pilot_id, gbifID = p$gbifID,
        institutionCode = p$institutionCode, sex_bceenet = p$sex_bceenet,
        image_number = j, image_url = field(m, "identifier"),
        media_license = field(m, "license"), media_creator = field(m, "creator"),
        media_rightsHolder = field(m, "rightsHolder"),
        media_references = field(m, "references"),
        declared_format = field(m, "format"),
        status = download$status, filename = download$filename,
        detected_format = download$format, bytes = download$bytes,
        image_review = "pending",
        stringsAsFactors = FALSE
      )
      Sys.sleep(0.5)
    }
  }
  record_rows[[i]] <- data.frame(
    pilot_id = p$pilot_id, gbifID = p$gbifID,
    institutionCode = p$institutionCode, catalogNumber = p$catalogNumber,
    gbif_url = p$gbif_url, publisher_reference = field(rec, "references"),
    sex_bceenet = p$sex_bceenet, sex_gbif = interpreted,
    sex_verbatim = original, sex_comparison = comparison,
    sex_identification_method = "not verified",
    occurrence_api_status = occurrence$status,
    occurrence_api_error = occurrence$error,
    verbatim_api_status = verbatim$status,
    verbatim_api_error = verbatim$error,
    direct_images_available = length(direct_images),
    images_attempted = n_try, images_downloaded = n_downloaded,
    stringsAsFactors = FALSE
  )
  cat("  Images downloaded:", n_downloaded, "of", n_try, "\n")
  cat("  GBIF sex:", interpreted, "| Verbatim sex:", original, "\n")
}

# 4. Save instructor-only pilot reports; do not overwrite Step 01.
records <- do.call(rbind, record_rows)
images <- if (length(image_rows)) do.call(rbind, image_rows) else
  data.frame(pilot_id = character(), gbifID = character(),
             image_url = character(), status = character(), filename = character())
write.csv(records, file.path("processed_data", "pilot_occurrence_results.csv"),
          row.names = FALSE, na = "", fileEncoding = "UTF-8")
write.csv(images, file.path("processed_data", "pilot_image_results.csv"),
          row.names = FALSE, na = "", fileEncoding = "UTF-8")

cat("\nPILOT SUMMARY\n")
print(records[, c("pilot_id", "institutionCode", "sex_bceenet", "sex_gbif",
                  "sex_verbatim", "direct_images_available", "images_downloaded")],
      row.names = FALSE)
cat("\nSpecimens with at least one downloaded image:",
    sum(records$images_downloaded > 0), "of", nrow(records), "\n")
cat("Total downloaded images:", sum(records$images_downloaded), "\n")
cat("See specimen_images/pilot and processed_data/pilot_*_results.csv.\n")
cat("Visually verify dorsal view, intact wing, resolution, image rights, and sex provenance before inclusion.\n")