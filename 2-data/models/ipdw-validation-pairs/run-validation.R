Sys.setenv(OMP_NUM_THREADS = "1", OPENBLAS_NUM_THREADS = "1")
suppressPackageStartupMessages(library(ipdw))
suppressPackageStartupMessages(library(terra))
suppressPackageStartupMessages(library(sf))
setwd("C:/courses/capstone4ds_Fazio")
source("3-scripts/1-functions.r")

out_dir <- "2-data/models/ipdw-validation-pairs"
if (file.exists(file.path(out_dir, "ipdw_cv_predictions.rds"))) {
  stop("Completed output already exists; refusing to overwrite it.")
}
started <- Sys.time()
log_step <- function(...) {
  cat(format(Sys.time(), "%H:%M:%S"), ..., "\n")
  flush.console()
}

# Rebuild the same 100 m cost raster used in the workbook.
study_area <- readRDS("2-data/processed/study_area.rds") %>%
  sf::st_transform("EPSG:6440")
study_extent <- study_area %>%
  sf::st_bbox() %>% sf::st_as_sfc() %>% sf::st_buffer(1000)
land_barrier <- sf::st_difference(study_extent, sf::st_union(study_area)) %>%
  sf::st_as_sf()
cost_raster <- ipdw::costrasterGen(
  pols = land_barrier, extent = "polys",
  projstr = sf::st_crs(study_area)$proj4string, resolution = 100
)
raster::crs(cost_raster) <- sf::st_crs(study_area)$wkt
log_step("Cost raster ready:", nrow(cost_raster), "rows x", ncol(cost_raster), "columns")

# Historical auxiliary run: recruitment is retained here for provenance.
# The final figure uses only the four water-quality predictors.
spec <- tibble::tribble(
  ~predictor, ~parameter, ~value_col,
  "do", "Dissolved oxygen", "mean",
  "sal", "Salinity", "mean",
  "turb", "Turbidity", "mean",
  "water_temp", "Water temperature", "mean",
  "oys_rec", "Oyster recruitment", "RecruitVal"
)

all_pairs <- vector("list", nrow(spec))
all_folds <- vector("list", nrow(spec))
names(all_folds) <- spec$predictor

for (j in seq_len(nrow(spec))) {
  current <- spec[j, ]
  log_step("Starting", current$parameter)
  points <- readRDS(file.path(
    "2-data/processed", paste0("proc_", current$predictor, ".rds")
  )) %>% sf::st_zm(drop = TRUE, what = "ZM") %>%
    sf::st_transform("EPSG:6440")
  xy <- sf::st_coordinates(points)[, 1:2, drop = FALSE]
  checkpoint <- file.path(out_dir, paste0("cv_pairs_", current$predictor, ".rds"))
  if (file.exists(checkpoint)) {
    completed <- readRDS(checkpoint)
    stopifnot(
      identical(completed$station_id, seq_len(nrow(points))),
      isTRUE(all.equal(completed$observed, points[[current$value_col]])),
      isTRUE(all.equal(unname(as.matrix(completed[c("x", "y")])), unname(xy)))
    )
    all_pairs[[j]] <- completed
    all_folds[[j]] <- readRDS(file.path(out_dir, paste0("folds_", current$predictor, ".rds")))
    log_step("Reusing verified checkpoint:", current$parameter)
    next
  }
  source_id <- if ("bin_id" %in% names(points)) {
    as.character(points$bin_id)
  } else if ("SiteID" %in% names(points)) {
    as.character(points$SiteID)
  } else as.character(seq_len(nrow(points)))

  set.seed(42)
  spatial_folds <- blockCV::cv_spatial(
    x = points, k = 5, size = 5000, selection = "random", plot = FALSE
  )
  all_folds[[j]] <- spatial_folds
  test_rows <- unlist(lapply(spatial_folds$folds_list, `[[`, 2))
  stopifnot(identical(sort(as.integer(test_rows)), seq_len(nrow(points))))

  pair_list <- vector("list", length(spatial_folds$folds_list))
  for (i in seq_along(spatial_folds$folds_list)) {
    train_idx <- spatial_folds$folds_list[[i]][[1]]
    test_idx <- spatial_folds$folds_list[[i]][[2]]
    stopifnot(length(intersect(train_idx, test_idx)) == 0L)
    log_step(current$parameter, "fold", i, "train:", length(train_idx), "test:", length(test_idx))
    prediction <- ipdw_manual(
      sf_ob = points[train_idx, ], cost_ras = cost_raster,
      range = 10000, par_list = current$value_col, dist_power = 0.25
    )
    predicted <- terra::extract(
      terra::rast(prediction), terra::vect(points[test_idx, ]), ID = FALSE
    )[[1]]
    pair_list[[i]] <- tibble::tibble(
      predictor = current$predictor, parameter = current$parameter,
      fold = i, station_id = test_idx, source_id = source_id[test_idx],
      x = xy[test_idx, 1], y = xy[test_idx, 2],
      observed = points[[current$value_col]][test_idx], predicted = predicted,
      valid_pair = is.finite(observed) & is.finite(predicted)
    )
    rm(prediction)
    invisible(gc())
  }
  pairs <- dplyr::bind_rows(pair_list) %>% dplyr::arrange(station_id)
  saveRDS(pairs, file.path(out_dir, paste0("cv_pairs_", current$predictor, ".rds")))
  saveRDS(spatial_folds, file.path(out_dir, paste0("folds_", current$predictor, ".rds")))
  all_pairs[[j]] <- pairs
  log_step("Completed", current$parameter, "valid pairs:", sum(pairs$valid_pair))
}

cv_predictions <- dplyr::bind_rows(all_pairs)
metrics <- cv_predictions %>%
  dplyr::group_by(predictor, parameter) %>%
  dplyr::summarise(
    n = dplyr::n(), n_valid = sum(valid_pair), coverage = mean(valid_pair),
    MAE = mean(abs(predicted[valid_pair] - observed[valid_pair])),
    RMSE = sqrt(mean((predicted[valid_pair] - observed[valid_pair])^2)),
    Bias = mean(predicted[valid_pair] - observed[valid_pair]),
    .groups = "drop"
  )
saved_metrics <- purrr::map_dfr(spec$predictor, function(id) {
  readRDS(file.path("2-data/models", paste0("stats_", id, ".rds"))) %>%
    dplyr::mutate(predictor = id)
})
comparison <- dplyr::left_join(
  metrics, saved_metrics %>% dplyr::select(predictor, MAE, RMSE, Bias),
  by = "predictor", suffix = c("_rerun", "_saved")
)
saveRDS(cv_predictions, file.path(out_dir, "ipdw_cv_predictions.rds"))
readr::write_csv(cv_predictions, file.path(out_dir, "ipdw_cv_predictions.csv"), na = "NA")
readr::write_csv(metrics, file.path(out_dir, "ipdw_cv_metrics.csv"))
readr::write_csv(comparison, file.path(out_dir, "comparison_with_saved_metrics.csv"))
inputs <- c(
  "3-scripts/1-functions.r", "3-scripts/3-environmental-rasters.qmd",
  "2-data/processed/study_area.rds",
  file.path("2-data/processed", paste0("proc_", spec$predictor, ".rds"))
)
saveRDS(list(
  started = started, finished = Sys.time(), seed = 42,
  k = 5L, block_size_m = 5000, dist_power = 0.25, max_range_m = 10000,
  crs = "EPSG:6440", cost_resolution_m = 100,
  input_md5 = tools::md5sum(inputs), session_info = sessionInfo(),
  geometry_handling = "Drop unused Z/M coordinates in working copies only; source files unchanged.",
  recruitment_note = "New five-fold validation using the same configuration as the water-quality predictors; the workbook does not contain its original fold-generation code."
), file.path(out_dir, "run_metadata.rds"))
print(metrics, width = Inf)
print(comparison, width = Inf)
log_step("FINISHED. Elapsed minutes:", round(as.numeric(difftime(Sys.time(), started, units = "mins")), 2))
