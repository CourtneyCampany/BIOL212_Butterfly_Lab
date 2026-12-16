# BIOL 212 Butterfly Research Lab
# Step 05: Assemble instructor-only inventory and verification queue.
# Run from the RStudio project root. No downloads or image edits.
batches <- c("B01", "B02", "B03")
target_sets <- 275L
out <- "processed_data"
read_csv <- function(path) {
  if (!file.exists(path)) stop("Missing file: ", path)
  x <- read.csv(path, colClasses = "character", check.names = FALSE,
                na.strings = c("", "NA"), stringsAsFactors = FALSE)
  x[is.na(x)] <- ""
  x
}
save_csv <- function(x, name) {
  write.csv(x, file.path(out, name), row.names = FALSE, na = "")
}
check <- function(ok, msg) {
  if (!isTRUE(ok)) stop(msg, call. = FALSE)
}
prefix <- file.path(out, paste0("bulk_", batches))
r <- do.call(rbind, lapply(paste0(prefix, "_review_screened.csv"), read_csv))
m <- do.call(rbind, lapply(paste0(prefix, "_image_manifest.csv"), read_csv))
a <- read_csv(file.path(out, "sex_metadata_audit.csv"))

# 1. Verify identifiers and join the reviewed specimens to metadata.
check(!anyDuplicated(r$batch_specimen_id) && !anyDuplicated(r$gbifID),
      "Duplicate specimen ID or GBIF ID in reviews.")
check(!anyDuplicated(m$image_id) && !anyDuplicated(a$gbifID),
      "Duplicate image ID or metadata GBIF ID.")
first <- match(r$batch_specimen_id, m$batch_specimen_id)
ai <- match(r$gbifID, a$gbifID)
check(!anyNA(first) && !anyNA(ai), "Unmatched specimen or metadata record.")
for (f in c("gbifID", "institutionCode", "sex_bceenet", "sex_audit_status")) {
  check(all(r[[f]] == m[[f]][first]), paste("Manifest disagreement:", f))
  check(all(r[[f]] == a[[f]][ai]), paste("Audit disagreement:", f))
}
check(all(r$image_review %in% c("provisionally_suitable",
                                "full_resolution_review", "unsuitable", "no_candidate_image")),
      "Unexpected or pending screening status.")
keep <- r$image_review %in% c("provisionally_suitable", "full_resolution_review")
check(all((r$selected_image_id != "") == keep), "Selected-image/status mismatch.")
si <- match(r$selected_image_id[keep], m$image_id)
check(!anyNA(si) && !anyDuplicated(si), "Selected images missing or repeated.")
check(all(m$batch_specimen_id[si] == r$batch_specimen_id[keep]) &&
        all(m$status[si] == "converted") &&
        all(m$image_role[si] == "candidate_view"),
      "Selected image does not match its specimen or is not a candidate PNG.")

# Check identities across ALL images, not just the selected views.
dup_key <- function(id, key) {
  z <- unique(data.frame(id = id, key = key))
  anyDuplicated(z$key[z$key != ""]) > 0
}
catalog_key <- ifelse(m$catalogNumber == "", "",
                      paste(m$institutionCode, m$catalogNumber, sep = "|"))
check(!dup_key(m$gbifID, catalog_key), "Catalog identity repeated across records.")
check(!dup_key(m$gbifID, m$image_url), "Image URL shared by different records.")

# 2. Master inventory. Retain source and rights information for every record.
inv <- r
inv$catalogNumber <- m$catalogNumber[first]
inv$gbif_url <- m$gbif_url[first]
for (f in intersect(c("sex_gbif", "sex_verbatim", "sex_identification_method",
                      "publisher_reference", "countryCode", "year", "month", "eventDate"), names(a))) {
  inv[[f]] <- a[[f]][ai]
}
for (f in c("image_url", "media_license", "media_creator", "media_rightsHolder",
            "media_references", "occurrence_license", "original_file",
            "png_file", "width", "height", "pixel_check")) {
  inv[[f]] <- ""
  inv[[f]][keep] <- m[[f]][si]
}
inv$label_pngs <- vapply(inv$batch_specimen_id, function(id) {
  paste(m$png_file[m$batch_specimen_id == id & m$status == "converted" &
                     m$image_role == "likely_label_view"], collapse = " | ")
}, character(1))

# 3. Check PNG signature and dimensions locally (not a full pixel decode).
png_check <- function(path, w, h) {
  if (!nzchar(path) || !file.exists(path)) return("missing_png")
  tryCatch({
    con <- file(path, "rb")
    on.exit(close(con), add = TRUE)
    raw <- readBin(con, "raw", n = 24)
    sig <- as.raw(c(137, 80, 78, 71, 13, 10, 26, 10))
    if (length(raw) != 24L || !identical(raw[1:8], sig) ||
        !identical(raw[13:16], charToRaw("IHDR"))) return("invalid_png_header")
    dims <- vapply(list(raw[17:20], raw[21:24]),
                   function(x) sum(as.integer(x) * 256^(3:0)), numeric(1))
    expected <- suppressWarnings(as.numeric(c(w, h)))
    if (anyNA(expected) || !all(dims == expected)) return("dimension_mismatch")
    "header_ok"
  }, error = function(e) "unreadable_png")
}
inv$local_png_check <- "not_selected"
inv$local_png_check[keep] <- mapply(png_check, inv$png_file[keep],