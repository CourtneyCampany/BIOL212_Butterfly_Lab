# BIOL 212 Butterfly Research Lab
# Step 04A: 40-specimen image pilot
# PNG conversion and contact sheets
# Instructor use only; image rights and sex provenance
# are not yet approved.

for (pkg in c("httr", "magick")) {
  if (!requireNamespace(pkg, quietly = TRUE)) {
    stop("Install missing package with install.packages(): ", pkg)
  }
}

input <- "processed_data/sex_metadata_audit.csv"
cache <- "processed_data/gbif_metadata_cache"
root <- "specimen_images/pilot_04A"

original_dir <- file.path(root, "originals")
png_dir <- file.path(root, "png")
sheet_dir <- file.path(root, "contact_sheets")

for (d in c(original_dir, png_dir, sheet_dir)) {
  dir.create(d, recursive = TRUE, showWarnings = FALSE)
}

read_csv <- function(path) {
  read.csv(path, colClasses = "character", na.strings = "",
           stringsAsFactors = FALSE)
}

save_csv <- function(x, path) {
  write.csv(x, path, row.names = FALSE, na = "")
}

# 1. Select eligible specimens

if (!file.exists(input)) stop("Run Step 03 first.")

audit <- read_csv(input)

museums <- c("NHMUK", "MCZ", "YPM", "SDNHM")

eligible <- audit[
  audit$institutionCode %in% museums &
    audit$sex_audit_status %in% c("agreement", "no_publisher_sex") &
    !is.na(audit$direct_images_available) &
    as.numeric(audit$direct_images_available) > 0, ]

# Avoid reusing the eight specimens from Step 02.

old_pilot <- "processed_data/pilot_occurrence_results.csv"

if (file.exists(old_pilot)) {
  eligible <- eligible[
    !eligible$gbifID %in% read_csv(old_pilot)$gbifID, ]
}

# Select five males and five females from each museum.
# Save the sample so reruns use the same 40 specimens.

sample_path <- "processed_data/pilot_04A_specimens.csv"

if (file.exists(sample_path)) {
  
  specimens <- read_csv(sample_path)
  
} else {
  
  set.seed(2122027)
  
  specimens <- do.call(rbind, lapply(museums, function(museum) {
    
    do.call(rbind, lapply(c("male", "female"), function(sex) {
      
      pool <- eligible[
        eligible$institutionCode == museum &
          eligible$sex_bceenet == sex, ]
      
      if (nrow(pool) < 5) {
        stop("Too few candidates: ", museum, " / ", sex)
      }
      
      pool[sample.int(nrow(pool), 5), ]
      
    }))
    
  }))
  
  specimens$pilot_id <- sprintf("A%02d", seq_len(nrow(specimens)))
  
  save_csv(specimens, sample_path)
}

stopifnot(
  nrow(specimens) == 40,
  !anyDuplicated(specimens$gbifID),
  !anyDuplicated(specimens$pilot_id),
  all(table(specimens$institutionCode,
            specimens$sex_bceenet) == 5)
)

# 2. Read media from cached GBIF metadata

field <- function(x, name) {
  
  if (!is.list(x)) return(NA_character_)
  
  v <- trimws(as.character(
    unlist(x[[name]], use.names = FALSE)
  ))
  
  v <- unique(v[!is.na(v) & nzchar(v)])
  
  if (length(v)) {
    paste(v, collapse = "; ")
  } else {
    NA_character_
  }
}

image_media <- function(record) {
  
  media <- record$media
  
  if (!length(media)) return(list())
  
  media <- Filter(function(m) {
    
    u <- field(m, "identifier")
    t <- field(m, "type")
    f <- field(m, "format")
    
    t <- if (is.na(t)) "" else gsub("[^a-z]", "", tolower(t))
    f <- if (is.na(f)) "" else tolower(f)
    
    !is.na(u) &&
      grepl("^https?://", u, ignore.case = TRUE) &&
      (t == "stillimage" || startsWith(f, "image/"))
    
  }, media)
  
  urls <- vapply(media, field, character(1), name = "identifier")
  
  media[!duplicated(urls)]
}

# 3. Identify original image formats

image_extension <- function(path) {
  
  b <- as.integer(readBin(path, "raw", n = 12))
  
  starts <- function(s) {
    length(b) >= length(s) &&
      all(b[seq_along(s)] == s)
  }
  
  if (starts(c(255, 216, 255))) return("jpg")
  
  if (starts(c(137, 80, 78, 71, 13, 10, 26, 10))) {
    return("png")
  }
  
  if (starts(c(73, 73, 42, 0)) ||
      starts(c(77, 77, 0, 42))) {
    return("tif")
  }
  
  if (starts(c(71, 73, 70, 56))) return("gif")
  
  if (length(b) >= 12 &&
      starts(c(82, 73, 70, 70)) &&
      all(b[9:12] == c(87, 69, 66, 80))) {
    return("webp")
  }
  
  NA_character_
}

# 4. Download original images

agent <- httr::user_agent(
  "Shepherd University BIOL 212 educational image pilot"
)

blocked_hosts <- character()

get_original <- function(url, stem) {
  
  existing <- list.files(original_dir, full.names = TRUE)
  
  existing <- existing[
    tools::file_path_sans_ext(basename(existing)) == stem
  ]
  
  if (length(existing) > 1) {
    stop("Multiple originals for ", stem)
  }
  
  if (length(existing) == 1 &&
      !is.na(image_extension(existing))) {
    return(existing)
  }
  
  host <- httr::parse_url(url)$hostname
  
  if (host %in% blocked_hosts) {
    stop("Host paused after HTTP 429.")
  }
  
  tmp <- tempfile(tmpdir = original_dir)
  
  on.exit(unlink(tmp), add = TRUE)
  
  res <- httr::GET(
    url,
    agent,
    httr::timeout(90),
    httr::write_disk(tmp, overwrite = TRUE)
  )
  
  Sys.sleep(0.5)
  
  status <- httr::status_code(res)
  
  if (status == 429) {
    blocked_hosts <<- unique(c(blocked_hosts, host))
  }
  
  if (status != 200) stop("HTTP ", status)
  
  ext <- image_extension(tmp)
  
  if (is.na(ext)) {
    stop("Response is not a recognized image file.")
  }
  
  dest <- file.path(original_dir, paste0(stem, ".", ext))
  
  if (!file.copy(tmp, dest, overwrite = TRUE)) {
    stop("Cannot save original.")
  }
  
  dest
}

# 5. Convert images to PNG
# No changes to resolution, brightness, or contrast.

convert_png <- function(original, dest) {
  
  img <- magick::image_read(original)
  info <- magick::image_info(img)
  
  if (nrow(info) != 1) {
    stop("Multiple image frames; review manually.")
  }
  
  tmp <- tempfile(tmpdir = png_dir, fileext = ".png")
  
  on.exit(unlink(tmp), add = TRUE)
  
  magick::image_write(img, path = tmp, format = "png")
  
  check <- magick::image_read(tmp)
  after <- magick::image_info(check)
  
  if (nrow(after) != 1 ||
      info$width != after$width ||
      info$height != after$height) {
    
    stop("PNG dimensions differ from source.")
  }
  
  # Compare decoded 8-bit pixel values for normal-sized images.
  
  pixels <- if (as.double(info$width) * info$height <= 20000000) {
    
    tryCatch({
      
      same <- identical(
        magick::image_data(img, channels = "rgba"),
        magick::image_data(check, channels = "rgba")
      )
      
      if (same) {
        "matched_8bit_rgba"
      } else {
        "different_review_required"
      }
      
    }, error = function(e) {
      "pixel_check_error_review_required"
    })
    
  } else {
    
    "not_checked_large_image"
    
  }
  
  if (!file.copy(tmp, dest, overwrite = TRUE)) {
    stop("Cannot save PNG.")
  }
  
  list(
    width = info$width,
    height = info$height,
    pixel_check = pixels
  )
}

# 6. Process all available photographs

rows <- list()

manifest_path <- "processed_data/pilot_04A_image_manifest.csv"

for (i in seq_len(nrow(specimens))) {
  
  p <- specimens[i, ]
  
  cat("\n", i, "/ 40:",
      p$pilot_id, p$institutionCode, "\n")
  
  cached <- file.path(
    cache,
    paste0(p$gbifID, "_occurrence.rds")
  )
  
  if (!file.exists(cached)) {
    stop("Missing cached GBIF record: ", p$gbifID)
  }
  
  record <- readRDS(cached)$data
  
  media <- image_media(record)
  
  if (!length(media)) {
    cat("No direct images found in cached record.\n")
    next
  }
  
  for (j in seq_along(media)) {
    
    m <- media[[j]]
    
    id <- paste0(
      p$pilot_id, "_img", sprintf("%02d", j)
    )
    
    url <- field(m, "identifier")
    
    original <- NA_character_
    png <- NA_character_
    width <- height <- NA_integer_
    pixel_check <- NA_character_
    
    status <- tryCatch({
      
      original <- get_original(url, id)
      
      png_dest <- file.path(
        png_dir, paste0(id, ".png")
      )
      
      result <- convert_png(original, png_dest)
      
      png <- png_dest
      width <- result$width
      height <- result$height
      pixel_check <- result$pixel_check
      
      "converted"
      
    }, error = function(e) {
      
      paste("failed:", conditionMessage(e))
      
    })
    
    rows[[length(rows) + 1L]] <- data.frame(
      
      pilot_id = p$pilot_id,
      image_id = id,
      gbifID = p$gbifID,
      
      institutionCode = p$institutionCode,
      catalogNumber = p$catalogNumber,
      
      sex_bceenet = p$sex_bceenet,
      sex_audit_status = p$sex_audit_status,
      
      gbif_url = p$gbif_url,
      image_url = url,
      
      media_license = field(m, "license"),
      media_creator = field(m, "creator"),
      media_rightsHolder = field(m, "rightsHolder"),
      media_references = field(m, "references"),
      
      occurrence_license = field(record, "license"),
      
      original_file = original,
      png_file = png,
      
      width = width,
      height = height,
      pixel_check = pixel_check,
      
      status = status,
      
      stringsAsFactors = FALSE
      
    )
    
    cat("  ", id, ":", status, "\n")
  }
  
  save_csv(do.call(rbind, rows), manifest_path)
}

if (!length(rows)) stop("No image URLs processed.")

manifest <- do.call(rbind, rows)

save_csv(manifest, manifest_path)

converted <- manifest[manifest$status == "converted", ]

# 7. Create museum contact sheets
# Only the thumbnails are resized.
# The measurement PNG files remain unchanged.

make_contact_sheet <- function(x, path) {
  
  grDevices::pdf(path, width = 11, height = 8.5)
  
  on.exit(grDevices::dev.off(), add = TRUE)
  
  par(
    mfrow = c(3, 3),
    mar = c(0.5, 0.2, 1.8, 0.2)
  )
  
  for (i in seq_len(nrow(x))) {
    
    thumb <- magick::image_resize(
      magick::image_read(x$png_file[i]),
      "500x500"
    )
    
    plot(as.raster(thumb))
    
    title(
      main = paste0(
        x$image_id[i], " | ",
        x$width[i], " x ", x$height[i]
      ),
      cex.main = 0.8,
      line = 0.3
    )
  }
}

for (museum in museums) {
  
  x <- converted[
    converted$institutionCode == museum, ]
  
  if (nrow(x)) {
    
    tryCatch(
      
      make_contact_sheet(
        x,
        file.path(sheet_dir, paste0(museum, ".pdf"))
      ),
      
      error = function(e) {
        cat("Contact sheet failed:", museum,
            conditionMessage(e), "\n")
      }
    )
  }
}

# 8. Create specimen review spreadsheet

review_path <- "processed_data/pilot_04A_review.csv"

# Preserve instructor edits if the script is rerun.

if (!file.exists(review_path)) {
  
  review <- specimens[, c(
    "pilot_id",
    "gbifID",
    "institutionCode",
    "sex_bceenet",
    "sex_audit_status"
  )]
  
  review$selected_image_id <- ""
  review$usable_dorsal_forewing <- "pending"
  review$sex_label_evidence <- "pending"
  review$license_review <- "pending"
  review$notes <- ""
  
  save_csv(review, review_path)
}

# 9. Summarize pilot results by museum

summary <- do.call(rbind, lapply(museums, function(m) {
  
  p <- specimens[specimens$institutionCode == m, ]
  
  x <- manifest[manifest$institutionCode == m, ]
  
  good <- x[x$status == "converted", ]
  
  data.frame(
    
    museum = m,
    
    specimens_selected = nrow(p),
    
    specimens_with_png =
      length(unique(good$pilot_id)),
    
    images_attempted = nrow(x),
    
    png_images = nrow(good)
    
  )
}))

save_csv(
  summary,
  "processed_data/pilot_04A_summary.csv"
)

# 10. Display final results

cat("\nEXPANDED IMAGE PILOT SUMMARY\n")

print(summary, row.names = FALSE)

cat("\nPIXEL CHECK SUMMARY\n")

print(table(converted$pixel_check, useNA = "ifany"))

cat(
  "\nImages requiring download/conversion review:",
  sum(manifest$status != "converted"),
  "\n"
)

cat("Contact sheets:", sheet_dir, "\n")

cat("Review CSV:", review_path, "\n")

cat("Image and sex verification remain pending.\n")

cat("\nSTEP 04A COMPLETE\n")