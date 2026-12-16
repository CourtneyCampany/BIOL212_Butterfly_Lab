# BIOL 212 - Butterfly Research Lab
# Step 01: Filter the BCEENET occurrence inventory.
#
# Run from the root of the RStudio project (not from scripts/).
# Install readxl once if needed: install.packages("readxl")
# This script does not download images or confirm specimen sex.
# The original Excel workbook is never modified.

if (!requireNamespace("readxl", quietly = TRUE)) {
  stop('Install readxl first: install.packages("readxl")')
}

input_file <- file.path(
  "raw_data", "PierisOccurrence_GBIF_AllData_2026-11-01_.xlsx"
)
output_dir <- "processed_data"

if (!file.exists(input_file)) {
  stop("Workbook not found at: ", input_file,
       "\nOpen the BIOL 212 RStudio project and check raw_data.")
}
dir.create(output_dir, showWarnings = FALSE, recursive = TRUE)

# 1. Read all columns as text to protect identifiers and avoid
#    mixed numeric/text entries in historic measurement columns.
raw <- as.data.frame(
  readxl::read_excel(input_file, sheet = 1, col_types = "text"),
  stringsAsFactors = FALSE
)

required <- c("gbifID", "species", "SexUpdated", "basisOfRecord",
              "mediaType", "individualCount", "institutionCode",
              "collectionCode", "catalogNumber")
missing_fields <- setdiff(required, names(raw))
if (length(missing_fields) > 0) {
  stop("Missing expected columns: ", paste(missing_fields, collapse = ", "))
}

clean <- function(x) {
  x <- trimws(as.character(x))
  x[!is.na(x) & !nzchar(x)] <- NA_character_
  x
}
for (column in names(raw)) raw[[column]] <- clean(raw[[column]])

# Preserve original workbook row numbers (row 1 is the header).
raw$source_row <- seq_len(nrow(raw)) + 1L
raw$SexUpdated <- tolower(raw$SexUpdated)

# 2. Sequential filters. Each removed row receives its first
#    exclusion reason, so every record can be accounted for.
audit <- data.frame(
  step = "Initial workbook",
  remaining = nrow(raw),
  removed = 0L,
  male = sum(raw$SexUpdated %in% "male"),
  female = sum(raw$SexUpdated %in% "female"),
  stringsAsFactors = FALSE
)
excluded <- data.frame(source_row = integer(), gbifID = character(),
                       institutionCode = character(), catalogNumber = character(),
                       SexUpdated = character(), reason = character())
candidates <- raw

apply_filter <- function(data, keep, label) {
  keep[is.na(keep)] <- FALSE
  rejected <- data[!keep, , drop = FALSE]
  if (nrow(rejected) > 0) {
    excluded <<- rbind(excluded, data.frame(
      source_row = rejected$source_row,
      gbifID = rejected$gbifID,
      institutionCode = rejected$institutionCode,
      catalogNumber = rejected$catalogNumber,
      SexUpdated = rejected$SexUpdated,
      reason = rep(label, nrow(rejected)),
      stringsAsFactors = FALSE
    ))
  }
  result <- data[keep, , drop = FALSE]
  audit <<- rbind(audit, data.frame(
    step = label,
    remaining = nrow(result),
    removed = nrow(rejected),
    male = sum(result$SexUpdated %in% "male"),
    female = sum(result$SexUpdated %in% "female"),
    stringsAsFactors = FALSE
  ))
  result
}

candidates <- apply_filter(
  candidates, tolower(candidates$species) == "pieris rapae",
  "Retain Pieris rapae"
)
candidates <- apply_filter(
  candidates, candidates$SexUpdated %in% c("male", "female"),
  "Require recorded male or female sex"
)
candidates <- apply_filter(
  candidates, toupper(candidates$basisOfRecord) == "PRESERVED_SPECIMEN",
  "Require preserved specimen"
)
candidates <- apply_filter(
  candidates, grepl("stillimage", tolower(candidates$mediaType), fixed = TRUE) &
    !is.na(candidates$mediaType),
  "Require still-image record"
)
candidates <- apply_filter(
  candidates, suppressWarnings(as.numeric(candidates$individualCount)) == 1,
  "Require individualCount = 1 (missing counts held out for review)"
)
candidates <- apply_filter(
  candidates, !is.na(candidates$gbifID) &
    grepl("^[0-9]+$", candidates$gbifID),
  "Require valid GBIF identifier"
)

# Potential duplicate records are held out for review, not arbitrarily
# resolved. Check GBIF ID and museum/catalog identity. Missing catalog
# numbers alone do not exclude a specimen.
is_duplicate <- function(x) {
  !is.na(x) & (duplicated(x) | duplicated(x, fromLast = TRUE))
}
museum_key <- ifelse(
  !is.na(candidates$institutionCode) & !is.na(candidates$catalogNumber),
  paste(toupper(candidates$institutionCode),
        toupper(candidates$catalogNumber), sep = "|"),
  NA_character_
)
duplicate_flag <- is_duplicate(candidates$gbifID) | is_duplicate(museum_key)
candidates <- apply_filter(
  candidates, !duplicate_flag,
  "Hold potential duplicate GBIF or museum/catalog records for review"
)

if (nrow(candidates) == 0L) {
  stop("No candidate specimens remain. Review the source workbook and filters.")
}

# 3. Keep relevant metadata, including morphology notes for later
#    image-quality screening. Do not copy historic pigmentation values
#    into the candidate manifest; we will collect our own measurements.
metadata <- c(
  "source_row", "gbifID", "iDigBio_coreID", "datasetKey", "occurrenceID",
  "species", "SexUpdated", "basisOfRecord", "mediaType", "individualCount",
  "institutionCode", "collectionCode", "catalogNumber",
  "countryCode", "stateProvince", "locality", "decimalLatitude",
  "decimalLongitude", "eventDate", "day", "month", "year", "YearUpdated",
  "DayOfYearUpdated", "license", "rightsHolder", "MorphologyNotes"
)
candidates <- candidates[, intersect(metadata, names(candidates)), drop = FALSE]
names(candidates)[names(candidates) == "SexUpdated"] <- "sex_bceenet"
candidates$gbif_url <- paste0("https://www.gbif.org/occurrence/", candidates$gbifID)
candidates$sex_museum <- NA_character_
candidates$sex_verification <- "pending"
candidates$image_status <- "not checked"

# 4. Count candidate males and females by museum. These are record
#    counts, not verified usable photographs. Balanced capacity is
#    the maximum number of male + female sets within each museum.
museum <- candidates$institutionCode
museum[is.na(museum)] <- "(unknown institution)"
counts <- table(museum, factor(candidates$sex_bceenet,
                               levels = c("male", "female")))
museum_summary <- data.frame(
  institutionCode = rownames(counts),
  male = as.integer(counts[, "male"]),
  female = as.integer(counts[, "female"]),
  stringsAsFactors = FALSE
)
museum_summary$total <- museum_summary$male + museum_summary$female
museum_summary$balanced_sets <- pmin(museum_summary$male, museum_summary$female)
museum_summary <- museum_summary[order(-museum_summary$total), , drop = FALSE]
rownames(museum_summary) <- NULL

# 5. Write reproducible instructor-side outputs (leave raw_data intact).
# Rerunning this script deliberately replaces these four output files.
write_output <- function(data, name) {
  write.csv(data, file.path(output_dir, name),
            row.names = FALSE, na = "", fileEncoding = "UTF-8")
}
stopifnot(nrow(candidates) + nrow(excluded) == nrow(raw),
          !anyDuplicated(candidates$gbifID))
write_output(candidates, "candidate_specimens.csv")
write_output(audit, "filter_summary.csv")
write_output(museum_summary, "museum_summary.csv")
write_output(excluded, "excluded_records.csv")

# 6. Display the results in the RStudio Console.
cat("\nFILTER SUMMARY\n")
print(audit, row.names = FALSE)
cat("\nCANDIDATES BY MUSEUM\n")
print(museum_summary, row.names = FALSE)
cat("\nTotal candidate specimens:", nrow(candidates),
    "\nCandidate males:", sum(candidates$sex_bceenet %in% "male"),
    "\nCandidate females:", sum(candidates$sex_bceenet %in% "female"),
    "\nMaximum within-museum balanced sets:", sum(museum_summary$balanced_sets),
    "\nTarget for final library: 275 verified sets (550 butterflies).\n",
    "\nIMPORTANT: Sex provenance, image access, and image quality remain unchecked.\n",
    sep = " ")
