IPDW observed versus predicted data

This directory contains a new spatial cross-validation run. The existing
workbook, functions and fitted rasters were not modified.

Main output files, written after all predictors finish:
  ipdw_cv_predictions.rds: combined tibble, including incomplete pairs.
  ipdw_cv_predictions.csv: the same rows in CSV format, missing values as NA.
  ipdw_cv_metrics.csv: pooled held-out prediction metrics for this run.
  comparison_with_saved_metrics.csv: new metrics beside earlier saved metrics.
  run_metadata.rds: settings, session information, timestamps and input hashes.

Each cv_pairs_*.rds file is a completed predictor checkpoint. Each folds_*.rds
file contains the corresponding blockCV partition object, including training
and test row indices. run-validation.R and run.log document execution.

Prediction table columns:
  predictor: short identifier matching proc_*.rds input files.
  parameter: display name for faceting.
  fold: withheld spatial fold, 1 through 5.
  station_id: row number in the corresponding processed input dataset.
  source_id: bin_id for water quality, SiteID for recruitment.
  x, y: observation coordinates in EPSG:6440.
  observed: processed bin mean, or RecruitVal for recruitment.
  predicted: interpolation using only training rows outside this fold.
  valid_pair: TRUE when both observed and predicted are finite.

Plot observed on x and predicted on y, filtering to valid_pair == TRUE.
Use parameter for facet labels and free scales for different parameter units.
Keep the full table when reporting coverage or missing observations.
Recruitment observations are source sites, rather than water-quality bins.

Settings match the water-quality workbook: seed 42, five spatial folds,
5000 m blocks, random block assignment, 100 m cost raster, distance power
0.25 and maximum interpolation range 10000 m.

The workbook has no original recruitment partition-generation code. Recruitment
is newly validated here using these same settings; it is not claimed to
reconstruct its original saved fold assignment.

Chlorophyll is excluded because it was dropped from the final interpolation
workflow. Sediment is excluded because it is categorical and was not fitted
using this continuous IPDW validation workflow.

Historical comparison: oxygen, salinity and water temperature reproduce the
earlier saved MAE, RMSE and bias to numerical precision. Turbidity does not:
the new pooled MAE
is approximately 0.701787, compared with 0.759287 in stats_turb.rds. The saved
turbidity statistics predate the regenerated processed input file, and the
original partitions are unavailable. The exact cause of this difference is
unverified. Use ipdw_cv_metrics.csv for statistics associated with these pairs.

Recruitment points have a zero Z coordinate in the processed source file.
The first recruitment attempt stopped because IPDW requires XY coordinates.
The unused Z/M dimensions were removed in working copies only. Completed
water-quality checkpoints were verified against their source observations
and XY coordinates before reuse. The log retains the failed attempt and
successful resumed execution. No processed source file was changed.

Completed output has 274 rows, including 271 complete observed/predicted pairs.
Oxygen, salinity and temperature have 68, 67 and 68 complete pairs; turbidity
has 58 of 61; recruitment has 10. Recruitment's new MAE is approximately
5.091, compared with 5.510 in the earlier saved statistics. Its original
partition-generation code was unavailable, so this is a new validation run.

Execution uses a separate local Rscript process, not cloud compute. The user's
interactive R console is not used. This directory is separate from original
model statistics and prediction rasters.

Final project use

The final observed-versus-predicted figure uses only dissolved oxygen, salinity,
turbidity and water temperature. Recruitment is excluded by the plotting chunk
in 3-scripts/3-environmental-rasters.qmd. Its checkpoints and combined-table rows
are retained to document this historical auxiliary validation run.
stats_oys_rec.rds is retained because run-validation.R reads it when comparing
this run with the earlier saved statistics. The unused ipdw_oys_rec.rds
interpolation object is not required by this helper or by the final figure.
