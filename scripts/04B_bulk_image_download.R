# BIOL 212 Butterfly Research Lab
# Step 04B: Bulk downloading in balanced, resumable batches.
# Instructor-only staging.

# SETTINGS: Increase batch_number only when ready
# for the NEXT batch.
# Rerunning the same batch resumes it.

batch_number <- 3L

target_sets <- c(
  NHMUK = 90L,
  SDNHM = 25L,
  YPM = 10L,
  MCZ = 15L
)

for (pkg in c("httr", "magick")) {
  if (!requireNamespace(pkg, quietly = TRUE)) {
    stop("Install missing package: ", pkg)
  }
}

stopifnot(
  length(batch_number) == 1L,
  batch_number >= 1L,
  all(target_sets >= 0),
  all(target_sets == as.integer(target_sets))
)

# 1. Load tested helper functions from Step 04A.
# Do not rerun the entire pilot script.

pilot_script <- "scripts/04A_expanded_image_pilot.R"

if (!file.exists(pilot_script)) {
  stop("Missing Step 04A script: ", pilot_script)
}

helpers <- c(
  "read_csv",
  "save_csv",
  "field",
  "image_media",
  "image_extension",
  "get_original",
  "convert_png",
  "make_contact_sheet"
)

loaded <- character()

for (expr in parse(file = pilot_script)) {
  
  if (is.call(expr) &&
      length(expr) == 3L &&
      identical(expr[[1]], as.name("<-")) &&
      is.symbol(expr[[2]]) &&
      as.character(expr[[2]]) %in% helpers &&
      is.call(expr[[3]]) &&
      identical(expr[[3]][[1]], as.name("function"))) {
    
    eval(expr, envir = environment())
    
    loaded <- c(loaded, as.character(expr[[2]]))
  }
}

if (!all(helpers %in% loaded)) {
  
  stop(
    "Could not load pilot helpers: ",
    paste(setdiff(helpers, loaded), collapse = ", ")
  )
}

# 2. Create batch folders

tag <- sprintf("B%02d", batch_number)

root <- file.path("specimen_images", "bulk", tag)

original_dir <- file.path(root, "originals")
png_dir <- file.path(root, "png_candidates")
label_dir <- file.path(root, "png_likely_labels")
sheet_dir <- file.path(root, "contact_sheets")

for (d in c(original_dir, png_dir, label_dir, sheet_dir)) {
  
  dir.create(
    d,
    recursive = TRUE,
    showWarnings = FALSE
  )
}

agent <- httr::user_agent(
  "Shepherd University BIOL 212 educational specimen library"
)

blocked_hosts <- character()

cache <- "processed_data/gbif_metadata_cache"

prefix <- file.path(
  "processed_data",
  paste0("bulk_", tag)
)

sample_path <- paste0(prefix, "_specimens.csv")
manifest_path <- paste0(prefix, "_image_manifest.csv")
review_path <- paste0(prefix, "_review.csv")

# 3. Identify eligible specimens

audit <- read_csv(
  "processed_data/sex_metadata_audit.csv"
)

museums <- names(target_sets)

eligible <- audit[
  audit$institutionCode %in% museums &
    audit$sex_bceenet %in% c("male", "female") &
    audit$sex_audit_status %in% c(
      "agreement",
      "no_publisher_sex"
    ) &
    !is.na(audit$direct_images_available) &
    as.numeric(audit$direct_images_available) > 0, ]

# Exclude specimens from both pilots and previous batches.

other_batches <- list.files(
  "processed_data",
  pattern = "^bulk_B[0-9]+_specimens[.]csv$",
  full.names = TRUE
)

other_batches <- other_batches[
  basename(other_batches) != basename(sample_path)
]

reserved_paths <- c(
  "processed_data/pilot_occurrence_results.csv",
  "processed_data/pilot_04A_specimens.csv",
  other_batches
)

reserved_paths <- reserved_paths[
  file.exists(reserved_paths)
]

reserved <- unique(
  unlist(
    lapply(
      reserved_paths,
      function(x) read_csv(x)$gbifID
    )
  )
)

eligible <- eligible[
  !eligible$gbifID %in% reserved, ]

# 4. Randomly select balanced specimens

if (file.exists(sample_path)) {
  
  specimens <- read_csv(sample_path)
  
  cat("Resuming saved batch", tag, "\n")
  
} else {
  
  set.seed(2122027 + batch_number)
  
  groups <- list()
  
  for (museum in museums) {
    
    pool <- eligible[
      eligible$institutionCode == museum, ]
    
    males <- pool[
      pool$sex_bceenet == "male", ]
    
    females <- pool[
      pool$sex_bceenet == "female", ]
    
    n <- min(
      target_sets[[museum]],
      nrow(males),
      nrow(females)
    )
    
    if (n < target_sets[[museum]]) {
      
      cat(
        "Reduced", museum,
        "quota to", n,
        "sets (remaining supply).\n"
      )
    }
    
    if (n > 0) {
      
      selected <- rbind(
        males[sample.int(nrow(males), n), ],
        females[sample.int(nrow(females), n), ]
      )
      
      # Random order prevents IDs from directly encoding sex.
      
      selected <- selected[
        sample.int(nrow(selected)), ]
      
      groups[[museum]] <- selected
    }
  }
  
  if (!length(groups)) {
    stop("No unused balanced sets remain.")
  }
  
  specimens <- do.call(rbind, groups)
  
  specimens$batch_specimen_id <- paste0(
    tag,
    "_",
    sprintf("%03d", seq_len(nrow(specimens)))
  )
  
  save_csv(specimens, sample_path)
}

stopifnot(
  nrow(specimens) > 0,
  !anyDuplicated(specimens$gbifID),
  !anyDuplicated(specimens$batch_specimen_id),
  !any(specimens$gbifID %in% reserved)
)

balance <- table(
  factor(specimens$institutionCode, levels = museums),
  factor(specimens$sex_bceenet,
         levels = c("male", "female"))
)

stopifnot(
  all(balance[, "male"] == balance[, "female"])
)

cat("\nBATCH", tag, "SPECIMEN SELECTION\n")

print(balance)

cat("Total specimens:", nrow(specimens), "\n")

required_cache <- file.path(
  cache,
  paste0(specimens$gbifID, "_occurrence.rds")
)

if (any(!file.exists(required_cache))) {
  stop("Some cached Step 03 metadata files are missing.")
}

# 5. Load progress from previous runs of this batch

rows <- list()

if (file.exists(manifest_path)) {
  
  previous <- read_csv(manifest_path)
  
  if (anyDuplicated(previous$image_id)) {
    stop("Duplicate image IDs in manifest.")
  }
  
  rows <- setNames(
    lapply(seq_len(nrow(previous)), function(i) {
      
      previous[i, , drop = FALSE]
      
    }),
    
    previous$image_id
  )
}

checkpoint <- function() {
  
  if (length(rows)) {
    save_csv(
      do.call(rbind, unname(rows)),
      manifest_path
    )
  }
}

# 6. Download and convert images

for (i in seq_len(nrow(specimens))) {
  
  p <- specimens[i, ]
  
  cat(
    "\n", i, "/", nrow(specimens),
    p$batch_specimen_id,
    p$institutionCode, "\n"
  )
  
  record <- readRDS(required_cache[i])$data
  
  media <- image_media(record)
  
  if (!length(media)) {
    
    cat("No direct images in cached record.\n")
    
    next
  }
  
  for (j in seq_along(media)) {
    
    m <- media[[j]]
    
    id <- paste0(
      p$batch_specimen_id,
      "_img",
      sprintf("%02d", j)
    )
    
    url <- field(m, "identifier")
    
    old <- rows[[id]]
    
    # Skip successfully completed images.
    
    if (!is.null(old)) {
      
      if (!identical(old$image_url, url)) {
        stop(
          "Cached image URL changed for ",
          id,
          "; review before resuming."
        )
      }
      
      if (identical(old$status, "converted") &&
          !is.na(old$original_file) &&
          !is.na(old$png_file) &&
          file.exists(old$original_file) &&
          file.exists(old$png_file)) {
        
        cat("  ", id, ": already complete\n")
        
        next
      }
    }
    
    original <- png <- NA_character_
    
    width <- height <- NA_integer_
    
    pixel_check <- role <- NA_character_
    
    status <- tryCatch({
      
      original <- get_original(url, id)
      
      dest <- file.path(
        png_dir,
        paste0(id, ".png")
      )
      
      result <- convert_png(original, dest)
      
      width <- result$width
      height <- result$height
      pixel_check <- result$pixel_check
      
      png <- dest
      
      role <- "candidate_view"
      
      # Separate likely NHMUK label photographs.
      # This rule is based on our 10-specimen pilot.
      # Final classification still requires visual review.
      
      if (p$institutionCode == "NHMUK" &&
          width == 1219 &&
          height == 800) {
        
        label_dest <- file.path(
          label_dir,
          basename(dest)
        )
        
        if (!file.copy(
          dest,
          label_dest,
          overwrite = TRUE
        )) {
          stop("Cannot separate probable label image.")
        }
        
        unlink(dest)
        
        png <- label_dest
        
        role <- "likely_label_view"
      }
      
      "converted"
      
    }, error = function(e) {
      
      paste("failed:", conditionMessage(e))
      
    })
    
    rows[[id]] <- data.frame(
      
      batch_id = tag,
      
      batch_specimen_id = p$batch_specimen_id,
      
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
      
      image_role = role,
      
      status = status,
      
      stringsAsFactors = FALSE
    )
    
    checkpoint()
    
    cat(
      "  ", id, ":", status,
      ifelse(is.na(role), "", role),
      "\n"
    )
  }
}

if (!length(rows)) {
  stop("No image URLs processed.")
}

manifest <- do.call(rbind, unname(rows))

save_csv(manifest, manifest_path)

converted <- manifest[
  manifest$status == "converted", ]

views <- converted[
  converted$image_role == "candidate_view", ]

labels <- converted[
  converted$image_role == "likely_label_view", ]

# 7. Generate contact sheets

for (museum in museums) {
  
  x <- views[
    views$institutionCode == museum, ]
  
  y <- labels[
    labels$institutionCode == museum, ]
  
  if (nrow(x)) {
    
    tryCatch(
      
      make_contact_sheet(
        x,
        file.path(
          sheet_dir,
          paste0(museum, "_candidates.pdf")
        )
      ),
      
      error = function(e) {
        cat("Contact sheet error:",
            conditionMessage(e), "\n")
      }
    )
  }
  
  if (nrow(y)) {
    
    tryCatch(
      
      make_contact_sheet(
        y,
        file.path(
          sheet_dir,
          paste0(museum, "_likely_labels.pdf")
        )
      ),
      
      error = function(e) {
        cat("Label sheet error:",
            conditionMessage(e), "\n")
      }
    )
  }
}

# 8. Generate screening spreadsheet
# Preserve any instructor edits on reruns.

if (!file.exists(review_path)) {
  
  review <- specimens[, c(
    
    "batch_specimen_id",
    "gbifID",
    "institutionCode",
    "sex_bceenet",
    "sex_audit_status"
    
  )]
  
  review$selected_image_id <- ""
  
  review$image_review <- "pending"
  
  review$sex_label_evidence <- "pending"
  
  review$license_review <- "pending"
  
  review$notes <- ""
  
  save_csv(review, review_path)
}

# 9. Summarize batch results

summary <- do.call(rbind, lapply(museums, function(m) {
  
  p <- specimens[
    specimens$institutionCode == m, ]
  
  x <- manifest[
    manifest$institutionCode == m, ]
  
  v <- views[
    views$institutionCode == m, ]
  
  l <- labels[
    labels$institutionCode == m, ]
  
  have_view <- p$batch_specimen_id %in% v$batch_specimen_id
  
  males <- sum(
    have_view & p$sex_bceenet == "male"
  )
  
  females <- sum(
    have_view & p$sex_bceenet == "female"
  )
  
  data.frame(
    
    museum = m,
    
    selected = nrow(p),
    
    males_with_view = males,
    
    females_with_view = females,
    
    potential_sets = min(males, females),
    
    images_attempted = nrow(x),
    
    candidate_png = nrow(v),
    
    likely_label_png = nrow(l),
    
    failed_images = sum(x$status != "converted")
    
  )
}))

save_csv(
  summary,
  paste0(prefix, "_summary.csv")
)

cat("\nBULK DOWNLOAD SUMMARY:", tag, "\n")

print(summary, row.names = FALSE)

cat("\nPIXEL CHECK SUMMARY\n")

print(table(converted$pixel_check, useNA = "ifany"))

cat(
  "\nPotential (not approved) sets:",
  sum(summary$potential_sets),
  "\n"
)

cat("Contact sheets:", sheet_dir, "\n")

cat("Review template:", review_path, "\n")

cat("Originals and PNGs are for instructor screening only.\n")

cat("\nSTEP 04B BATCH COMPLETE\n")