gfisher_comparison_example <- function() {
  environment <- new.env(parent = globalenv())
  sys.source(source_path("inst", "examples", "gfisher_comparison.R"), envir = environment)
  environment
}

gfisher_comparison_fixture <- function(directory) {
  dir.create(directory)
  write_csv <- function(data, name) {
    utils::write.csv(data, file.path(directory, name), row.names = FALSE)
  }
  write_csv(data.frame(Spec_Viame_Dash = c("fish-code", "shrimp-code"),
                       Species = c("FISH", "SHRIMP")), "Species List.csv")
  write_csv(data.frame(VIAME = c("FISH", "SHRIMP"), Truth = c("FISH", "SHRIMP")),
            "Species List Match.csv")
  ids <- paste0("2024NCO00", 1:3)
  write_csv(data.frame(REFERENCE = c("reader1", "reader2", "reader3"), LAB = "PC",
                       FISH = c(2, 0, 0), SHRIMP = c(0, 1, 1)), "maxn3LABS_93to24.csv")
  write_csv(data.frame(REFERENCE = c("reader1", "reader2", "reader3"),
                       SITE_ID = ids, YEAR = 2024, LAB = "PC"), "env3LABS_93to24.csv")
  write_csv(data.frame(ReferenceID = ids, StartTime = "00:00:10", EndTime = "00:00:20"),
            "All GFISHER Read Times.csv")
  write_csv(data.frame(Frame = c(10, 20),
                       Timestamp = c("00:00:10.000 UTC", "00:00:20.000 UTC")),
            "final_filled_key_v3.csv")
  track <- function(name, labels = character(), scores = numeric(), frames = rep(10, length(labels))) {
    lines <- if (length(labels)) {
      paste(seq_along(labels), "video", frames, 0, 0, 10, 10, 0.01, 0,
            labels, scores, sep = ",")
    } else character()
    path <- file.path(directory, paste0(name, ".csv"))
    writeLines(c("# VIAME tracks", "# written for comparison fixture", lines), path)
    path
  }
  old <- c(track("old1", c("fish-code", "fish-code", "fish-code"), c(0.9, 0.85, 1), c(10, 10, 99)),
           track("old2", "fish-code", 0.8), track("old3"))
  new <- c(track("new1", c("fish-code", "fish-code"), c(0.95, 0.9)),
           track("new2", "shrimp-code", 0.9), track("new3", "shrimp-code", 0.8))
  reviewed <- c(track("truth1", c("FISH", "FISH"), c(0, 0.01)),
                track("truth2", "SHRIMP", 0), track("truth3", "SHRIMP", 0))
  manifest <- function(files, version) {
    data.frame(file = files, Deployment = ids, year = 2024, Version = version)
  }
  list(directory = directory, old = manifest(old, "old"), new = manifest(new, "new"),
       truth = manifest(reviewed, "reviewed"),
       windows = data.frame(Deployment = ids, start_frame = 10, end_frame = 20))
}

test_that("legacy GFISHER recreates Part II counts without mixing model versions", {
  example <- gfisher_comparison_example()
  directory <- tempfile("gfisher-legacy-")
  on.exit(unlink(directory, recursive = TRUE), add = TRUE)
  fixture <- gfisher_comparison_fixture(directory)
  result <- example$run_gfisher_legacy(
    rbind(fixture$old, fixture$new), directory, file.path(directory, "output"), "unused",
    windows = fixture$windows, thresholds = c(0.5, 0.8, 1),
    min_occurrences = 0, render = FALSE
  )
  expect_equal(nrow(result$counts), 3 * 2 * 2 * 3)
  expect_false(anyDuplicated(result$counts[c("Deployment", "Version", "Confidence", "Species")]) > 0)
  expect_true(all(result$legacy$VIAME_MaxN > 0 | result$legacy$Manual > 0))
  counts <- subset(result$counts, Species == "FISH" & Version == "old" & Confidence == 0.5)
  expect_equal(counts$VIAME_MaxN, c(2, 1, 0))
  expect_equal(counts$Manual, c(2, 0, 0))
  # Strict historical threshold excludes a prediction exactly equal to 0.8.
  counts <- subset(result$counts, Species == "FISH" & Version == "old" & Confidence == 0.8)
  expect_equal(counts$VIAME_MaxN, c(2, 0, 0))
  expect_true(all(c("REFERENCE", "SITE_ID", "LAB", "YEAR", "Model_info") %in% names(result$legacy)))
  metric <- subset(result$pooled, Species == "FISH" & Version == "old" & Confidence == 0.5)
  expect_equal(metric[c("tp", "fp", "fn", "tn")], data.frame(tp = 1L, fp = 1L, fn = 0L, tn = 1L),
               ignore_attr = TRUE)
  expect_equal(metric$f1_score, 2 / 3)
  expect_equal(metric$fpr, 0.5)
  expect_equal(metric$mae, 1 / 3)
  expect_equal(nrow(subset(result$counts, Confidence == 1)), 12)
  expect_true(all(subset(result$counts, Confidence == 1)$VIAME_MaxN == 0))
  path <- file.path(directory, "output", "Part II - Groundtruthing", "Combined_Species_AllModels.csv")
  expected <- result$legacy[rev(seq_len(nrow(result$legacy))), ]
  expected_path <- file.path(directory, "historic.csv")
  utils::write.csv(expected, expected_path, row.names = FALSE)
  expect_true(example$check_gfisher_historic(path, expected_path))
  expected$VIAME_MaxN[1] <- expected$VIAME_MaxN[1] + 1
  utils::write.csv(expected, expected_path, row.names = FALSE)
  expect_error(example$check_gfisher_historic(path, expected_path), "count output differs")
})

test_that("reviewed tracks remain fixed truth and paired models retain manual anchoring", {
  example <- gfisher_comparison_example()
  directory <- tempfile("gfisher-reviewed-")
  on.exit(unlink(directory, recursive = TRUE), add = TRUE)
  fixture <- gfisher_comparison_fixture(directory)
  result <- example$run_gfisher_reviewed(
    rbind(fixture$old, fixture$new), fixture$truth, directory, file.path(directory, "output"), "unused",
    windows = fixture$windows, thresholds = c(0.5, 0.8, 1), species = "FISH", render = FALSE
  )
  expect_equal(nrow(result$counts), 3 * 2 * 3)
  expect_identical(unique(result$counts$Species), "FISH")
  counts <- subset(result$counts, Version == "old" & Confidence == 0.8)
  expect_equal(counts$VIAME_MaxN, c(2, 1, 0))
  expect_equal(counts$Manual, c(2, 0, 0))
  high <- subset(result$counts, Confidence == 1)
  expect_equal(high$Manual, rep(c(2, 0, 0), 2))
  expect_true(all(high$VIAME_MaxN == 0))
  new <- subset(result$pooled, Version == "new" & Confidence == 0.5)
  expect_equal(new$f1_score, 1)
  expect_equal(new$mae, 0)
  bundle <- readRDS(result$bundle_path)
  expect_equal(nrow(bundle$pairs), 9)
  expect_equal(subset(bundle$pairs, Confidence == 0.5)$Absolute_Error_Improvement, c(0, 1, 0))
  expect_true(bundle$settings$reference_unthresholded)
  expect_setequal(names(bundle$manifests), c("models", "reference"))
  legacy <- example$run_gfisher_legacy(
    fixture$old, directory, file.path(directory, "legacy"), "unused",
    windows = fixture$windows, min_occurrences = 0, render = FALSE
  )
  expect_identical(names(result$legacy), names(legacy$legacy))
})

test_that("comparison rejects ambiguous inputs and audits incomplete cohorts", {
  example <- gfisher_comparison_example()
  directory <- tempfile("gfisher-inputs-")
  on.exit(unlink(directory, recursive = TRUE), add = TRUE)
  fixture <- gfisher_comparison_fixture(directory)
  map <- example$gfisher_label_map(directory)
  expect_error(example$gfisher_tracks(rbind(fixture$old, fixture$old), map), "unique keys")
  expect_error(example$gfisher_tracks(fixture$old, map, fixture$windows[-1, ]), "reading window")
  missing <- fixture$old
  missing$file[1] <- file.path(directory, "not-read.csv")
  expect_error(example$gfisher_tracks(missing, map), "Missing track file")
  models <- example$gfisher_tracks(rbind(fixture$old, fixture$new[-3, ]), map, fixture$windows)
  truth <- example$gfisher_manual(directory, 0)$counts
  expect_warning(result <- example$gfisher_compare(models, truth, unique(truth$video_id), 0.5),
                 "deployments excluded")
  expect_setequal(unique(result$aligned$Deployment), fixture$old$Deployment[1:2])
  expect_error(example$gfisher_compare(models, truth, unique(truth$video_id), NA_real_), "thresholds")
  expect_error(example$gfisher_compare(models, truth, "unread", 0.5), "No common")
})

test_that("a different deployment writes exactly the archived Part II column layout", {
  example <- gfisher_comparison_example()
  data_dir <- source_path("inst", "extdata", "SEFSC")
  manifest <- example$gfisher_manifest(file.path(data_dir, "2024-NCO-155_tracks.csv"), "v2.5")
  directory <- tempfile("gfisher-archive-schema-")
  on.exit(unlink(directory, recursive = TRUE), add = TRUE)
  expect_warning(result <- example$run_gfisher_legacy(
    manifest, data_dir, directory, "unused", species = "LUTJANUS_CAMPECHANUS", render = FALSE
  ), "Excluding unmapped species")
  archived <- utils::read.csv(source_path(
    "inst", "Historic Output", "Part II - Groundtruthing", "Combined_Species_AllModels.csv"
  ), check.names = FALSE)
  expect_identical(names(result$legacy), names(archived))
  expect_equal(nrow(result$counts), 10)
  expect_true(all(result$counts$Manual == 9))
  expect_identical(unique(result$counts$Species), "LUTJANUS_CAMPECHANUS")
  # Historic CP thresholds differ from the package reader's column-8 score.
  expect_equal(subset(result$counts, Confidence == 0.5)$VIAME_MaxN, 6)
})

test_that("two-model reports include ROC, count analyses and manual-anchored improvement", {
  skip_if_not_installed("rmarkdown")
  skip_if_not_installed("knitr")
  skip_if_not(rmarkdown::pandoc_available())
  example <- gfisher_comparison_example()
  directory <- tempfile("gfisher-render-")
  on.exit(unlink(directory, recursive = TRUE), add = TRUE)
  fixture <- gfisher_comparison_fixture(directory)
  template <- normalizePath(source_path("inst", "examples", "gfisher_comparison_report.Rmd"))
  result <- example$run_gfisher_reviewed(
    rbind(fixture$old, fixture$new), fixture$truth, directory, file.path(directory, "output"), template,
    windows = fixture$windows, thresholds = c(0.5, 0.8, 1), species = "FISH"
  )
  expect_true(file.exists(result$report_paths[["FISH"]]))
  html <- paste(readLines(result$report_paths[["FISH"]], warn = FALSE), collapse = "\n")
  for (text in c("Threshold selection", "ROC and precision-recall operating curves", "Bland-Altman",
                 "Linear and Poisson", "Model-to-model improvement", "Per-year performance")) {
    expect_true(grepl(text, html, fixed = TRUE), info = text)
  }
  figures <- list.files(file.path(directory, "output", "Part III - Data Analysis", "Figures"))
  expect_true(all(c("fish_roc.png", "fish_model_improvement.png", "fish_model_counts.png",
                    "fish_bland_altman.png", "fish_2024_allconf_lmplots.png") %in% figures))
})

test_that("manually configured mounted paths work for both comparison parts", {
  example <- gfisher_comparison_example()
  directory <- tempfile("gfisher workstation ")
  dir.create(directory)
  on.exit(unlink(directory, recursive = TRUE), add = TRUE)
  fixture <- gfisher_comparison_fixture(file.path(directory, "bucket mount"))
  bucket_dir <- fixture$directory
  models <- example$gfisher_manifest(
    file.path(bucket_dir, c("old1.csv", "old2.csv", "old3.csv")), "old", years = 2024
  )
  models$Deployment <- fixture$old$Deployment
  windows <- example$gfisher_read_windows(
    file.path(bucket_dir, "All GFISHER Read Times.csv"),
    file.path(bucket_dir, "final_filled_key_v3.csv")
  )
  legacy <- example$run_gfisher_legacy(
    models, bucket_dir, file.path(directory, "legacy output"), "unused",
    species = "FISH", thresholds = c(0.5, 1), min_occurrences = 0, render = FALSE
  )
  reviewed <- example$run_gfisher_reviewed(
    models, fixture$truth, bucket_dir, file.path(directory, "reviewed output"), "unused",
    windows = windows, species = "FISH", thresholds = c(0.5, 1), render = FALSE
  )
  expect_equal(windows$start_frame, rep(10, 3))
  expect_equal(windows$end_frame, rep(20, 3))
  expect_equal(legacy$counts$Manual, reviewed$counts$Manual)
  expect_identical(names(legacy$legacy), names(reviewed$legacy))
  expect_true(file.exists(file.path(directory, "reviewed output", "Part III - Data Analysis", "comparison.rds")))
})
