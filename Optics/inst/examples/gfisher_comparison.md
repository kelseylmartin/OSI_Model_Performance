# GFISHER: original manual counts and reviewed-track comparisons

`gfisher_comparison.R` is a new, standalone two-part example; it leaves the older
examples and package S4 workflow unchanged. Source it to define the functions.
No data are processed, packages installed, or prompts opened just by sourcing.
All results are ordinary tables. Package APIs provide VIAME ingestion, MaxN,
count alignment, binary metrics, PR, Bland-Altman and confusion-matrix plots.

Prerequisites: install Optics and its existing dependencies, plus `rmarkdown`,
`knitr` and Pandoc to render HTML (`rmarkdown::pandoc_available()`). Use
`render = FALSE` to generate only tables and the saved report bundle.

```r
example_dir <- system.file("examples", package = "Optics")
source(file.path(example_dir, "gfisher_comparison.R"))
template <- file.path(example_dir, "gfisher_comparison_report.Rmd")
data_dir <- system.file("extdata", "SEFSC", package = "Optics")
```

In a checkout, use `example_dir <- "Optics/inst/examples"` instead. Use a fresh
output directory for each run, so old per-species reports cannot be mistaken for
new results. Files in an existing output directory are overwritten.

## Cloud workstation: edit the paths in the script

Open `gfisher_comparison.R` and edit the **EDIT THESE PATHS** section at the top:

```r
bucket_dir <- path.expand("~/my_gcs_bucket")
data_dir <- file.path(bucket_dir, "sefsc/gfisher/helpers")
```

In that same section, edit `model_files`, `model_versions`, `reviewed_files`,
`output_dir` and `report_template` for your files. Use the bucket's existing
mounted filesystem path, not a `gs://` URI. Helper data can also use a local path.

Then uncomment the shared setup and whichever **RUN** block you need at the
bottom: Part 1 for original manual counts, Part 2 for reviewed tracks, or both.
Source the edited script or run its sections in RStudio. No environment
variables, separate manifest CSVs or command-line launcher are needed.

## Part 1: retain the original wide manual-count format

This runnable bundled-data example compares one original AI track file to
`maxn3LABS_93to24.csv`. It uses both species mapping CSVs, the environmental
reference/site key, and the original inclusive manual reading windows.

```r
manifest <- gfisher_manifest(
  file.path(data_dir, "2024-NCO-155_tracks.csv"), versions = "v2.5"
)
legacy <- run_gfisher_legacy(
  manifest, data_dir, output_dir = "gfisher-original-manual",
  report_template = template,
  species = c("SERIOLA_DUMERILI", "LUTJANUS_CAMPECHANUS")
)
legacy$report_paths
utils::browseURL(legacy$report_paths[["SERIOLA_DUMERILI"]])
```

Omit `species` to report every discovered/matched species. Change `data_dir` to
your original helper-data directory for the full historical dataset. It needs:

- `maxn3LABS_93to24.csv` (original wide manual database)
- `env3LABS_93to24.csv` (`REFERENCE`, `SITE_ID`, `YEAR`, `LAB`, plus survey metadata)
- `Species List.csv` and `Species List Match.csv`
- `All GFISHER Read Times.csv` and `final_filled_key_v3.csv`

For several models, **list their files and version labels explicitly**:

```r
manifest <- gfisher_manifest(
  files = c("tracks/v2.5/2024-NCO-155_tracks.csv",
            "tracks/v3/2024-NCO-155_tracks.csv"),
  versions = c("v2.5", "v3")
)
# Pass this manifest to run_gfisher_legacy() with the same manual database.
```

For many deployments, combine one manifest per model using `rbind()`. Do not
recursively ingest every CSV in a directory: `_ST`, subset exports, cameras,
and different versions must not accidentally be pooled. There must be exactly
one file per deployment/version. Choose the intended camera/export explicitly.
For unrecognized names, edit `manifest$Deployment` and `manifest$year`.
`gfisher_manifest()` handles historic `19E_`/`19W_` and camera suffixes; pass
`years = 2022` for yearless 2022 site names.

### Historical compatibility and exact checks

The legacy part preserves the meaningful Part II conventions from
`Optics Model Performance.R`: column **11** species confidence, strict
`score > threshold`, the original ten confidence thresholds, species present in
**more than 20** manual database deployments, removal of manually empty stations,
species-name matching, deployment MaxN, removal of double-zero export rows,
`Model_info`, and environmental metadata columns. The occurrence filter is
calculated over the full manual database, not just the model evaluation subset.
`min_occurrences = 0` is useful for tiny custom fixtures, not historic replication.

Both parts write the **same archived Part II schema regardless of deployment**:
`Deployment`, `year`, `Version`, `Confidence`, `Species`, `VIAME_MaxN`, `Manual`,
`Model_info`, followed by the environmental metadata. The reference method
changes where `Manual` comes from, not the output format. All track CSVs use
the same VIAME layout.

An optional numeric regression check is available when rerunning an original
dataset. Supply its track file, version, helper files, and identical thresholds
and species scope:

```r
original <- gfisher_manifest("original-tracks/19E_DP004_tracks.csv", "v2.5")
recreated <- run_gfisher_legacy(
  original, data_dir = "original-helper-data",
  output_dir = "gfisher-recreated", report_template = template
)
check_gfisher_historic(
  "gfisher-recreated/Part II - Groundtruthing/Combined_Species_AllModels.csv",
  "Optics/inst/Historic Output/Part II - Groundtruthing/Combined_Species_AllModels.csv"
)
```

The check requires matching column names, deployment/species/version/threshold
keys, and all manual/model counts, independent of row order. It fails on missing,
extra or duplicated comparisons. It does not certify every environmental field.
The archived HTML contains analyses beyond this single-deployment CSV, so that
CSV alone cannot reproduce every historical report figure.

Intentional corrections are not hidden: model versions are never collapsed by
year; missing reference files/count records are not treated as zeros; rows with
missing model metadata are rejected; several raw labels mapped to the same
taxon are combined **before** frame MaxN rather than arbitrarily keeping a
duplicate. These corrections can expose differences from older results.
Unmapped model labels are explicitly warned about and written to
`Unmapped_Species.csv`, following the historic mapping exclusions.

## Part 2: new human-in-the-loop counts in VIAME track format

Human-reviewed tracks use the **same VIAME CSV format** as model predictions:
two header lines, frame column 3, detection confidence column 8, first category
column 10, species confidence column 11. The reviewed reference is **fixed and
never thresholded**. Its confidence may still reflect the original AI score.
It must represent a completed human read, including corrected counts and labels,
not merely an untouched AI export. Labels may use the mapped manual taxonomy.

```r
models <- gfisher_manifest(
  c("v2.5/2024-NCO-155_tracks.csv", "v3/2024-NCO-155_tracks.csv"),
  c("v2.5", "v3")
)
reviewed <- gfisher_manifest(
  "human-reviewed/2024-NCO-155_tracks.csv", "manual-reviewed"
)
windows <- gfisher_read_windows(
  file.path(data_dir, "All GFISHER Read Times.csv"),
  file.path(data_dir, "final_filled_key_v3.csv")
)
result <- run_gfisher_reviewed(
  models, reviewed, data_dir, output_dir = "gfisher-reviewed-manual",
  report_template = template, windows = windows,
  score_column = "species"
)
```

Supply one model to compare AI versus new manual counts, or multiple versions
for **AI versus AI versus the same manual reference**. Both track inputs are
trimmed to identical reading windows. Part 2 uses inclusive `>=` thresholds,
consistent with the package. Use `score_column = "detection"` if that is the
intended confidence field for the new model.

For independently defined windows, supply a table with `Deployment`,
`start_frame`, `end_frame`. Use `windows = NULL` only when both inputs represent
the same complete video read. Missing windows fail rather than silently
evaluating different sections. All track files need the same frame numbering
and temporal sampling; track IDs do not need to match. MaxN is **simultaneous
frame abundance**, not the number of unique tracks.

A header-only file explicitly represents a completed zero-detection read.
A missing file never does. Missing model/reference deployment overlaps appear
in `Comparison_Coverage.csv`. By default all versions use the intersection of
completed deployments. `common_cohort = FALSE` enables per-model cohorts, but
then pooled comparisons can be confounded by different survey samples.

For an AI-to-AI agreement study without manual data, a model can be passed as
`reference_manifest` with `reference_label = "Model A (not manual truth)"`.
Those results are agreement with that fixed model, **not manual accuracy**;
use the human-reviewed or original wide reference for improvement claims.

## Outputs and enhanced report

Both parts write `Part II - Groundtruthing/Combined_Species_AllModels.csv` with
the historic column layout and environmental metadata, removing double-zero rows.
`Aligned_Counts_With_Zeros.csv`
retains a fixed deployment/species universe for all thresholds so true negatives
and ROC are valid. Original manual analysis excludes FWRI as before; Part II
retains its metadata. `remove_large_schools = TRUE` in Part 1 removes manual
codes 299/399/999 **before all report calculations**, without altering Part II.
By default codes are retained unchanged, with a report warning; there is no
silent recoding of literal counts into school categories.

Each species gets a styled, self-contained HTML analysis report with a floating
contents panel and high-resolution saved figures. It includes count agreement,
relaxed agreement, MAE/RMSE, linear and Poisson summaries, year/threshold scatter
panels, count-difference histograms, F1/precision/recall threshold curves,
deployment-level ROC and PR operating curves, confusion matrices, Bland-Altman,
and paired model count/error-improvement plots anchored to the manual reference.

`Part III - Data Analysis` contains pooled and annual metric CSVs, selected
thresholds, pairwise model count changes at the **same** threshold, and the
historically named `Combined_False_Pos_Neg.csv` for nonzero-only comparisons.
The latter uses current package metric conventions, not the historic repeated
per-observation flags: agreement/difference are group means, precision/F1 are
zero without predictions, and undefined rates remain missing. Full analysis
metrics include true negatives; they intentionally differ from zero-truncated
historic summaries. Thresholds maximize F1, with ties resolved by lower MAE then
higher confidence; this replaces the historic weighted optimum.

ROC connects tested deployment operating points, not object detections.
No full AUC is invented from the sparse grid; classes without both reference
outcomes receive an explanatory message. Do not feed threshold-aggregated counts
into the package's raw-score object-detection ROC API. Threshold selections are
exploratory; validate on independent videos before claiming model improvement.
The saved `comparison.rds` contains settings, input manifests, frame bounds,
audit tables, results and R session details for reproducibility.
