# Standalone, table-based GFISHER workflow. Source this file, then run either
# part below. See gfisher_comparison.md for manifests and reproducibility notes.
# Only ingestion unwraps an OpticsDetections object; all comparisons are tables.

# ---- EDIT THESE PATHS for your workstation ----
bucket_dir <- path.expand("~/my_gcs_bucket")
data_dir <- file.path(bucket_dir, "sefsc/gfisher/helpers")
model_files <- file.path(bucket_dir, c(
  "sefsc/gfisher/output/v2.5/2024-NCO-155_tracks.csv",
  "sefsc/gfisher/output/v3/2024-NCO-155_tracks.csv"
))
model_versions <- c("v2.5", "v3")
reviewed_files <- file.path(bucket_dir, "sefsc/gfisher/reviewed/2024-NCO-155_tracks.csv")
output_dir <- file.path(path.expand("~"), "gfisher-output")
report_template <- "Optics/inst/examples/gfisher_comparison_report.Rmd"
# For an installed example, use:
# report_template <- system.file("examples", "gfisher_comparison_report.Rmd", package = "Optics")

gfisher_id <- function(x) gsub("[-_]", "", toupper(trimws(x)))
gfisher_species <- function(x) toupper(trimws(x))

gfisher_csv <- function(path, required) {
  if (!file.exists(path)) stop("Missing input: ", path)
  data <- utils::read.csv(path, check.names = FALSE, stringsAsFactors = FALSE)
  if (!all(required %in% names(data))) {
    stop(path, " is missing columns: ", paste(setdiff(required, names(data)), collapse = ", "))
  }
  data
}

gfisher_unique <- function(data, keys, label) {
  if (anyNA(data[keys]) || anyDuplicated(data[keys])) {
    stop(label, " must have nonmissing, unique keys: ", paste(keys, collapse = ", "))
  }
  invisible(data)
}

# Explicit versions prevent different runs of a deployment from being merged.
# Override Deployment for camera/site IDs that cannot be inferred from filenames.
gfisher_manifest <- function(files, versions, years = NULL) {
  if (!length(files) || !length(versions) ||
      !length(versions) %in% c(1L, length(files))) {
    stop("Supply files and either one version or one version per file.")
  }
  deployment <- sub("(_[0-9]+\\.[0-9]+)?[ _]cam.*$", "",
                    sub("_tracks.*\\.csv$", "", basename(files)), ignore.case = TRUE)
  deployment <- sub("^19W_", "2019W", deployment)
  deployment <- sub("^19E_", "2019E", deployment)
  if (is.null(years)) years <- as.integer(substr(deployment, 1, 4))
  if (!length(years) %in% c(1L, length(files)) || anyNA(years)) {
    stop("Supply years explicitly for filenames without a four-digit year.")
  }
  years <- rep(years, length.out = length(files))
  add_year <- years == 2022 & grepl("^[A-Za-z]", deployment)
  deployment[add_year] <- paste0("2022", deployment[add_year])
  data.frame(file = files, Deployment = gfisher_id(deployment), year = years,
             Version = rep(versions, length.out = length(files)))
}

# Reproduce the historic inclusive min(start)/max(end) manual reading window.
gfisher_read_windows <- function(timing_file, frame_key_file) {
  timing <- gfisher_csv(timing_file, c("ReferenceID", "StartTime", "EndTime"))
  key <- gfisher_csv(frame_key_file, c("Frame", "Timestamp"))
  clock <- function(x) {
    value <- as.POSIXct(x, format = "%H:%M:%S", tz = "UTC")
    if (anyNA(value)) stop("Invalid reading time in ", timing_file)
    format(value, "%H:%M:%S", tz = "UTC")
  }
  key$clock <- sub("\\..*$", "", key$Timestamp)
  timing$Deployment <- gfisher_id(timing$ReferenceID)
  dplyr::bind_rows(lapply(split(timing, timing$Deployment), function(rows) {
    start <- key$Frame[key$clock %in% clock(rows$StartTime)]
    end <- key$Frame[key$clock %in% clock(rows$EndTime)]
    if (!length(start) || !length(end) || min(start) > max(end)) {
      stop("Cannot resolve reading window for ", rows$Deployment[1])
    }
    data.frame(Deployment = rows$Deployment[1],
               start_frame = min(start), end_frame = max(end))
  }))
}

gfisher_label_map <- function(data_dir) {
  species <- gfisher_csv(file.path(data_dir, "Species List.csv"),
                        c("Spec_Viame_Dash", "Species"))
  matches <- gfisher_csv(file.path(data_dir, "Species List Match.csv"), c("VIAME", "Truth"))
  species <- unique(data.frame(raw = gfisher_species(species$Spec_Viame_Dash),
                              label = gfisher_species(species$Species)))
  matches <- unique(data.frame(label = gfisher_species(matches$VIAME),
                              canonical = gfisher_species(matches$Truth)))
  gfisher_unique(species, "raw", "Species map")
  gfisher_unique(matches, "label", "Truth species map")
  dplyr::left_join(species, matches, by = "label")
}

gfisher_tracks <- function(manifest, label_map, windows = NULL,
                           score_column = c("species", "detection"),
                           reference = FALSE) {
  score_column <- match.arg(score_column)
  required <- c("file", "Deployment", "year", "Version")
  if (!all(required %in% names(manifest)) || !nrow(manifest)) {
    stop("Manifest requires rows with: ", paste(required, collapse = ", "))
  }
  manifest$Deployment <- gfisher_id(manifest$Deployment)
  if (anyNA(manifest[required]) ||
      any(!nzchar(as.matrix(manifest[c("file", "Deployment", "Version")])))) {
    stop("Manifest fields cannot be missing or empty.")
  }
  if (any(!is.finite(manifest$year))) stop("Manifest years must be finite numbers.")
  gfisher_unique(manifest, c("Deployment", "Version"), "Track manifest")
  if (any(!file.exists(manifest$file))) stop("Missing track file: ", manifest$file[!file.exists(manifest$file)][1])
  if (!is.null(windows)) {
    windows$Deployment <- gfisher_id(windows$Deployment)
    gfisher_unique(windows, "Deployment", "Reading windows")
    manifest <- dplyr::left_join(manifest, windows, by = "Deployment")
    if (anyNA(manifest[c("start_frame", "end_frame")])) {
      stop("Every track file needs a reading window; supply explicit full-video bounds if appropriate.")
    }
    if (any(!is.finite(manifest$start_frame) | !is.finite(manifest$end_frame) |
            manifest$start_frame > manifest$end_frame)) stop("Invalid reading window bounds.")
  }
  unmapped <- list()
  tables <- lapply(seq_len(nrow(manifest)), function(i) {
    row <- manifest[i, ]
    # Header-only CSVs explicitly declare completed reads with zero detections.
    raw <- readr::read_csv(row$file, skip = 2, col_names = FALSE,
                          col_types = readr::cols(.default = "c"), show_col_types = FALSE)
    if (nrow(readr::problems(raw))) stop("Malformed track CSV: ", row$file)
    if (!nrow(raw)) {
      return(data.frame(video_id = character(), frame_index = numeric(),
                        category_name = character(), score = numeric(), Version = character()))
    }
    if (ncol(raw) < 11L) stop("Expected at least 11 VIAME columns: ", row$file)
    data <- Optics::read_viame_csv(row$file, video_id = row$Deployment)@data
    if (nrow(data) != nrow(raw)) stop("Track ingestion lost rows: ", row$file)
    if (score_column == "species") data$score <- as.numeric(raw[[11]])
    if (anyNA(data$frame_index) || any(!is.finite(data$frame_index)) ||
        anyNA(data$category_name) || any(!nzchar(trimws(data$category_name)))) {
      stop("Invalid frames or species in ", row$file)
    }
    if (!reference && any(!is.finite(data$score) | data$score < 0 | data$score > 1)) {
      stop("Model confidence must be in [0, 1]: ", row$file)
    }
    labels <- gfisher_species(data$category_name)
    mapped <- label_map$canonical[match(labels, label_map$raw)]
    # Reviewed CSVs may already use manual labels rather than VIAME codes.
    mapped[labels %in% label_map$canonical] <- labels[labels %in% label_map$canonical]
    missing <- is.na(mapped) | !nzchar(mapped)
    if (any(missing)) {
      unmapped[[i]] <<- data.frame(file = row$file, label = unique(labels[missing]))
      warning("Excluding unmapped species from ", basename(row$file), ": ",
              paste(unique(labels[missing]), collapse = ", "),
              ". See Unmapped_Species.csv; extend the species maps to include them.")
    }
    data$category_name <- mapped
    data <- data[!missing, ]
    if (!is.null(windows)) {
      data <- data[data$frame_index >= row$start_frame & data$frame_index <= row$end_frame, ]
    }
    data$Version <- rep(row$Version, nrow(data))
    data[c("video_id", "frame_index", "category_name", "score", "Version")]
  })
  list(data = dplyr::bind_rows(tables), manifest = manifest,
       unmapped = dplyr::bind_rows(unmapped))
}

gfisher_maxn <- function(data) {
  # calculate_maxn groups by exact score, so collapse scores AFTER filtering.
  data$score <- rep(1, nrow(data))
  Optics::calculate_maxn(data)[c("video_id", "category_name", "maxn")]
}

gfisher_metadata <- function(data_dir) {
  metadata <- gfisher_csv(file.path(data_dir, "env3LABS_93to24.csv"),
                         c("REFERENCE", "SITE_ID", "YEAR", "LAB"))
  metadata$REFERENCE <- gfisher_id(metadata$REFERENCE)
  metadata$SITE_ID <- gfisher_id(metadata$SITE_ID)
  metadata$Deployment <- ifelse(metadata$YEAR < 2024 | metadata$LAB == "FWRI",
                                metadata$REFERENCE, metadata$SITE_ID)
  gfisher_unique(metadata, "REFERENCE", "Environmental reference key")
  metadata
}

gfisher_manual <- function(data_dir, min_occurrences = 20, deployments = NULL) {
  wide <- gfisher_csv(file.path(data_dir, "maxn3LABS_93to24.csv"), c("REFERENCE", "LAB"))
  metadata <- gfisher_metadata(data_dir)
  names(wide) <- toupper(names(wide))
  species <- setdiff(names(wide), c("REFERENCE", "LAB"))
  counts <- wide[species]
  if (any(!vapply(counts, is.numeric, logical(1)))) stop("Manual species counts must be numeric.")
  counts[is.na(counts)] <- 0
  if (any(as.matrix(counts) < 0)) stop("Manual counts cannot be negative.")
  keep <- species[colSums(counts > 0) > min_occurrences]
  if (!length(keep)) stop("No species pass the manual occurrence filter.")
  wide[species] <- counts
  wide <- wide[rowSums(wide[keep]) > 0, c("REFERENCE", keep)]
  wide$REFERENCE <- gfisher_id(wide$REFERENCE)
  wide <- dplyr::left_join(wide, metadata[c("REFERENCE", "Deployment")], by = "REFERENCE")
  if (!is.null(deployments)) wide <- wide[!is.na(wide$Deployment) & wide$Deployment %in% deployments, ]
  if (anyNA(wide$Deployment)) stop("Manual references are missing environmental deployment keys.")
  gfisher_unique(wide, "Deployment", "Manual deployment counts")
  truth <- tidyr::pivot_longer(wide, dplyr::all_of(keep),
                              names_to = "category_name", values_to = "maxn")
  truth$video_id <- truth$Deployment
  list(counts = truth[c("video_id", "category_name", "maxn")], metadata = metadata)
}

gfisher_metrics <- function(data, groups = c("year", "Version", "Confidence", "Species")) {
  data$model_count <- data$VIAME_MaxN
  data$truth_count <- data$Manual
  data |>
    dplyr::group_by(dplyr::across(dplyr::all_of(groups))) |>
    dplyr::group_modify(function(rows, keys) {
      binary <- Optics::calculate_binary_metrics(rows, group_vars = character(),
                                                 total_comparisons = nrow(rows))
      difference <- rows$truth_count - rows$model_count
      dplyr::mutate(binary, n = nrow(rows), agree = mean(difference == 0),
                    relaxed = mean(abs(difference) <= 1), difference = mean(difference),
                    mae = mean(abs(difference)), rmse = sqrt(mean(difference^2)))
    }) |>
    dplyr::ungroup()
}

gfisher_legacy_metrics <- function(metrics) {
  dplyr::rename(metrics, Agree = agree, Difference = difference, Relaxed = relaxed,
                TP = tp, FP = fp, FN = fn, TN = tn, Precision = precision,
                Recall_TPR = recall, F1 = f1_score, FPR = fpr, FNR = fnr,
                Accuracy = accuracy, False_P_Ratio = false_positive_ratio,
                False_N_Ratio = false_negative_ratio,
                Total_Actual_Positives = n) |>
    dplyr::mutate(Total_Actual_Positives = TP + FN, Total_Actual_Negatives = FP + TN) |>
    dplyr::select(-dplyr::any_of(c("score", "mcc_num", "mcc_den")))
}

gfisher_model_pairs <- function(counts) {
  versions <- unique(counts$Version)
  if (length(versions) < 2L) return(data.frame())
  dplyr::bind_rows(lapply(utils::combn(versions, 2, simplify = FALSE), function(pair) {
    keys <- c("Deployment", "year", "Confidence", "Species")
    a <- counts[counts$Version == pair[1], c(keys, "Manual", "VIAME_MaxN")]
    b <- counts[counts$Version == pair[2], c(keys, "Manual", "VIAME_MaxN")]
    joined <- dplyr::inner_join(a, b, by = keys, suffix = c("_A", "_B"))
    if (any(joined$Manual_A != joined$Manual_B)) stop("Models have inconsistent reference counts.")
    dplyr::transmute(joined, dplyr::across(dplyr::all_of(keys)),
                      Model_A = pair[1], Model_B = pair[2], Manual = Manual_A,
                      Count_A = VIAME_MaxN_A, Count_B = VIAME_MaxN_B,
                      Count_Change = Count_B - Count_A,
                      Absolute_Error_Improvement = abs(Count_A - Manual) - abs(Count_B - Manual))
  }))
}

check_gfisher_historic <- function(recreated_csv, historic_csv) {
  keys <- c("Deployment", "year", "Version", "Confidence", "Species")
  columns <- c(keys, "VIAME_MaxN", "Manual")
  actual <- gfisher_csv(recreated_csv, columns)
  expected <- gfisher_csv(historic_csv, columns)
  gfisher_unique(actual, keys, "Recreated output")
  gfisher_unique(expected, keys, "Historic output")
  if (!setequal(names(actual), names(expected))) stop("Historic output column names differ.")
  order_rows <- function(data) data[do.call(order, data[keys]), columns]
  actual <- order_rows(actual)
  expected <- order_rows(expected)
  rownames(actual) <- rownames(expected) <- NULL
  difference <- all.equal(actual, expected, check.attributes = FALSE, tolerance = 1e-10)
  if (!isTRUE(difference)) stop("Historic count output differs: ", paste(difference, collapse = "; "))
  invisible(TRUE)
}

# Core shared by both parts. Evaluation is on the intersection of explicitly
# completed model/reference deployments, never treating a missing file as zero.
gfisher_compare <- function(models, truth_counts, truth_deployments, thresholds,
                             threshold_rule = c(">", ">="), common_cohort = TRUE,
                             species = NULL) {
  threshold_rule <- match.arg(threshold_rule)
  if (!is.numeric(thresholds) || !length(thresholds) ||
      any(!is.finite(thresholds) | thresholds < 0 | thresholds > 1)) {
    stop("thresholds must be finite numbers in [0, 1].")
  }
  thresholds <- sort(unique(thresholds))
  versions <- unique(models$manifest$Version)
  gfisher_unique(truth_counts, c("video_id", "category_name"), "Reference MaxN")
  by_version <- lapply(versions, function(version) {
    intersect(models$manifest$Deployment[models$manifest$Version == version], truth_deployments)
  })
  common <- Reduce(intersect, by_version)
  if (common_cohort && !length(common)) stop("No common completed deployments across models and reference.")
  coverage <- dplyr::bind_rows(lapply(seq_along(versions), function(i) {
    ids <- models$manifest$Deployment[models$manifest$Version == versions[i]]
    data.frame(Deployment = ids, Version = versions[i],
               reference_available = ids %in% truth_deployments,
               included = ids %in% if (common_cohort) common else by_version[[i]])
  }))
  if (any(!coverage$included)) warning("Some deployments excluded; inspect Comparison_Coverage.csv.")
  all_ids <- unique(coverage$Deployment[coverage$included])
  classes <- sort(unique(c(
    truth_counts$category_name[truth_counts$video_id %in% all_ids],
    models$data$category_name[models$data$video_id %in% all_ids]
  )))
  if (!is.null(species)) {
    species <- gfisher_species(species)
    if (any(!species %in% classes)) stop("Requested species not found: ", paste(setdiff(species, classes), collapse = ", "))
    classes <- species
  }
  if (!length(classes)) stop("No species available for comparison.")
  aligned <- dplyr::bind_rows(lapply(seq_along(versions), function(i) {
    version <- versions[i]
    ids <- if (common_cohort) common else by_version[[i]]
    if (!length(ids)) stop("No reference deployments for model ", version)
    base <- expand.grid(video_id = ids, category_name = classes, stringsAsFactors = FALSE)
    truth <- dplyr::left_join(base, truth_counts, by = c("video_id", "category_name"))
    truth$maxn <- tidyr::replace_na(truth$maxn, 0)
    data <- models$data[models$data$Version == version & models$data$video_id %in% ids &
                          models$data$category_name %in% classes, ]
    dplyr::bind_rows(lapply(thresholds, function(threshold) {
      selected <- if (threshold_rule == ">") data$score > threshold else data$score >= threshold
      counts <- gfisher_maxn(data[selected, ])
      out <- Optics::align_counts(counts, truth, by = c("video_id", "category_name"))
      out <- dplyr::left_join(out, models$manifest[models$manifest$Version == version,
                                                  c("Deployment", "year")],
                              by = c("video_id" = "Deployment"))
      dplyr::transmute(out, Deployment = video_id, year = year, Version = version,
                        Confidence = threshold, Species = category_name,
                        VIAME_MaxN = model_count, Manual = truth_count,
                        Model_info = paste(year, version, threshold, sep = "_"))
    }))
  }))
  list(aligned = aligned, coverage = coverage)
}

gfisher_write_report <- function(comparison, output_dir, report_template,
                                  metadata = NULL, remove_large_schools = FALSE,
                                  exclude_labs = "FWRI", render = TRUE,
                                  settings = list()) {
  part2 <- file.path(output_dir, "Part II - Groundtruthing")
  part3 <- file.path(output_dir, "Part III - Data Analysis")
  dir.create(part2, recursive = TRUE, showWarnings = FALSE)
  dir.create(file.path(part3, "Figures"), recursive = TRUE, showWarnings = FALSE)
  dir.create(file.path(part3, "Analysis Reports"), showWarnings = FALSE)
  aligned <- comparison$aligned
  if (!is.null(metadata)) {
    metadata <- metadata[metadata$Deployment %in% aligned$Deployment, ]
    gfisher_unique(metadata, "Deployment", "Environmental deployment key")
    aligned <- dplyr::left_join(aligned, metadata, by = "Deployment")
    if (anyNA(aligned$LAB)) stop("Missing environmental metadata for compared deployments.")
    if (anyNA(aligned$YEAR) || any(aligned$year != aligned$YEAR)) {
      stop("Manifest years do not match environmental deployment years.")
    }
  }
  legacy <- dplyr::filter(aligned, VIAME_MaxN != 0 | Manual != 0)
  write_csv <- function(data, path) utils::write.csv(data, path, row.names = FALSE, na = "")
  write_csv(legacy, file.path(part2, "Combined_Species_AllModels.csv"))
  write_csv(comparison$coverage, file.path(part2, "Comparison_Coverage.csv"))
  if (nrow(comparison$unmapped)) {
    write_csv(comparison$unmapped, file.path(part2, "Unmapped_Species.csv"))
  }
  write_csv(aligned, file.path(part2, "Aligned_Counts_With_Zeros.csv"))
  if ("LAB" %in% names(aligned)) aligned <- dplyr::filter(aligned, !LAB %in% exclude_labs)
  if (remove_large_schools) aligned <- dplyr::filter(aligned, !Manual %in% c(299, 399, 999))
  if (!nrow(aligned)) stop("No comparisons remain after analysis filters.")
  # Retain the old analysis filename, but do not use its zero-truncated universe for ROC.
  legacy_analysis <- dplyr::filter(aligned, VIAME_MaxN != 0 | Manual != 0)
  if (nrow(legacy_analysis)) {
    write_csv(gfisher_legacy_metrics(gfisher_metrics(legacy_analysis)),
              file.path(part3, "Combined_False_Pos_Neg.csv"))
  }
  metrics <- gfisher_metrics(aligned)
  pooled <- gfisher_metrics(aligned, c("Version", "Confidence", "Species"))
  best <- pooled |>
    dplyr::group_by(Version, Species) |>
    dplyr::arrange(dplyr::desc(f1_score), mae, dplyr::desc(Confidence), .by_group = TRUE) |>
    dplyr::slice_head(n = 1) |>
    dplyr::ungroup()
  write_csv(metrics, file.path(part3, "Performance_By_Year.csv"))
  write_csv(pooled, file.path(part3, "Performance_All_Years.csv"))
  write_csv(best, file.path(part3, "Selected_Thresholds.csv"))
  pairs <- gfisher_model_pairs(aligned)
  if (nrow(pairs)) write_csv(pairs, file.path(part3, "Model_Count_Comparisons.csv"))
  bundle <- list(counts = aligned, metrics = metrics, pooled = pooled, best = best,
                 coverage = comparison$coverage, settings = settings,
                 pairs = pairs, unmapped = comparison$unmapped,
                 manifests = comparison$manifests, session = utils::sessionInfo(),
                 remove_large_schools = remove_large_schools, exclude_labs = exclude_labs)
  bundle_path <- file.path(part3, "comparison.rds")
  saveRDS(bundle, bundle_path)
  reports <- character()
  if (render) {
    if (!requireNamespace("rmarkdown", quietly = TRUE) || !rmarkdown::pandoc_available()) {
      stop("Rendering requires rmarkdown, knitr and Pandoc; tables were written to ", output_dir)
    }
    if (!file.exists(report_template)) stop("Missing report template: ", report_template)
    classes <- sort(unique(aligned$Species))
    filenames <- make.unique(gsub("[^a-z0-9_-]", "_", tolower(classes)), sep = "-")
    reports <- vapply(seq_along(classes), function(i) {
      rmarkdown::render(
        report_template, output_file = paste0(filenames[i], "-analysis.html"),
        output_dir = normalizePath(file.path(part3, "Analysis Reports")),
        params = list(bundle = normalizePath(bundle_path), species = classes[i],
                      figures = normalizePath(file.path(part3, "Figures"))),
        envir = new.env(parent = globalenv()), quiet = TRUE
      )
    }, character(1))
    names(reports) <- classes
  }
  invisible(list(counts = aligned, legacy = legacy, metrics = metrics, pooled = pooled,
                 best = best, coverage = comparison$coverage, report_paths = reports,
                 bundle_path = bundle_path))
}

# PART 1: Original wide manual MaxN versus one or several AI model versions.
run_gfisher_legacy <- function(manifest, data_dir, output_dir, report_template,
                                windows = gfisher_read_windows(
                                  file.path(data_dir, "All GFISHER Read Times.csv"),
                                  file.path(data_dir, "final_filled_key_v3.csv")),
                                thresholds = c(seq(0.1, 0.9, 0.1), 0.95),
                                min_occurrences = 20, species = NULL,
                                common_cohort = TRUE, remove_large_schools = FALSE,
                                render = TRUE) {
  models <- gfisher_tracks(manifest, gfisher_label_map(data_dir), windows, "species")
  manual <- gfisher_manual(data_dir, min_occurrences, models$manifest$Deployment)
  comparison <- gfisher_compare(models, manual$counts, unique(manual$counts$video_id),
                                 thresholds, ">", common_cohort, species)
  comparison$unmapped <- models$unmapped
  comparison$manifests <- list(models = models$manifest)
  gfisher_write_report(
    comparison, output_dir, report_template, manual$metadata,
    remove_large_schools = remove_large_schools, render = render,
    settings = list(part = "Original manual MaxN", score = "Species confidence (column 11)",
                    threshold_rule = ">", common_cohort = common_cohort,
                    min_occurrences = min_occurrences, windowed = !is.null(windows))
  )
}

# PART 2: The same count comparison with human-reviewed VIAME track CSV truth.
# Supply ALL model versions together to compare their improvement against the
# same manual reference. A model may also be the reference, but is not truth.
run_gfisher_reviewed <- function(manifest, reference_manifest, data_dir, output_dir,
                                  report_template, windows, species = NULL,
                                  thresholds = c(seq(0.1, 0.9, 0.1), 0.95),
                                  score_column = c("species", "detection"),
                                  reference_label = "Human-reviewed tracks",
                                  common_cohort = TRUE, render = TRUE) {
  score_column <- match.arg(score_column)
  labels <- gfisher_label_map(data_dir)
  models <- gfisher_tracks(manifest, labels, windows, score_column)
  if (length(unique(reference_manifest$Version)) != 1L) stop("Supply one fixed reference, not multiple versions.")
  truth <- gfisher_tracks(reference_manifest, labels, windows, score_column, reference = TRUE)
  counts <- gfisher_maxn(truth$data)
  comparison <- gfisher_compare(models, counts, truth$manifest$Deployment, thresholds,
                                 ">=", common_cohort, species)
  comparison$unmapped <- dplyr::bind_rows(models$unmapped, truth$unmapped)
  comparison$manifests <- list(models = models$manifest, reference = truth$manifest)
  gfisher_write_report(
    comparison, output_dir, report_template, metadata = gfisher_metadata(data_dir),
    exclude_labs = character(), render = render,
    settings = list(part = reference_label, score = paste(score_column, "confidence"),
                    threshold_rule = ">=", common_cohort = common_cohort,
                    windowed = !is.null(windows), reference_unthresholded = TRUE)
  )
}

# ---- RUN the part you need after editing the paths above ----
# Uncomment the shared setup and your chosen comparison block.
#
# models <- gfisher_manifest(model_files, model_versions)
#
# Part 1: original wide manual counts.
# legacy <- run_gfisher_legacy(
#   models, data_dir, file.path(output_dir, "original-manual"), report_template
# )
#
# Part 2: human-reviewed track CSVs, using the same model files.
# reviewed <- gfisher_manifest(reviewed_files, "manual-reviewed")
# windows <- gfisher_read_windows(
#   file.path(data_dir, "All GFISHER Read Times.csv"),
#   file.path(data_dir, "final_filled_key_v3.csv")
# )
# result <- run_gfisher_reviewed(
#   models, reviewed, data_dir, file.path(output_dir, "reviewed-manual"),
#   report_template, windows = windows
# )
