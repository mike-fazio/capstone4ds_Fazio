# Export saved model outputs for print. No models are refitted.
library(maxnet)
library(terra)
library(sf)
library(tmap)

out <- file.path("4-tables-and-figures", "figs", "print")
dir.create(out, recursive = TRUE, showWarnings = FALSE)

for (kind in c("wqp", "si")) {
  filename <- if (kind == "wqp") "maxent_final_model.rds" else "comp_me_final_model.rds"
  model <- readRDS(file.path("2-data", "models", filename))
  vars <- names(model$samplemeans)
  if (kind == "si") vars <- setdiff(vars, "Dissolved.Oxygen")
  pdf(file.path(out, paste0("resp_curves_", kind, ".pdf")),
      width = 6.5, height = 4.3, pointsize = 10, useDingbats = FALSE)
  par(mfrow = c(2, 3), mar = c(3.7, 3.7, 1, 0.7),
      mgp = c(2.3, 0.65, 0), cex = 0.8)
  for (v in vars) {
    maxnet::response.plot(model, v, type = "logistic", ylim = c(0, 1),
                          ylab = "Predicted suitability (logistic)")
  }
  dev.off()
}

tmap_mode("plot")
template <- rast("2-data/rasters/complete_mask.tif")
wqp <- rast("2-data/rasters/maxent_suitability.tif")
shared <- rast("2-data/rasters/comp_me_suitability.tif")
hsi <- project(rast("2-data/hsm/normalized_suitability.tif"), shared)
breaks <- seq(0, 1, by = 0.2)
rcl <- cbind(head(breaks, -1), tail(breaks, -1), 1:5)
classify_suitability <- function(x) {
  classify(x, rcl, right = FALSE, include.lowest = TRUE, others = NA)
}
wqp_class <- classify_suitability(wqp)
shared_class <- classify_suitability(shared)
hsi_class <- classify_suitability(hsi)
difference <- hsi_class - shared_class
key <- data.frame(ID = 1:5, Suitability = c(
  "Low", "Intermediate-low", "Intermediate", "Intermediate-high", "High"
))
bbox <- st_bbox(c(xmin = xmin(template), ymin = ymin(template),
                  xmax = xmax(template), ymax = ymax(template)),
                crs = st_crs(crs(template)))

export_map <- function(x, title, filename, comparison = FALSE) {
  if (comparison) {
    color_scale <- tm_scale_continuous(
      values = c("#b35806", "#f7f7f7", "#542788"), limits = c(-4, 4), midpoint = 0,
      ticks = c(-4, 0, 4), labels = c("MaxEnt", "Agree", "HSI"),
      value.na = "transparent"
    )
  } else {
    levels(x) <- key
    color_scale <- tm_scale_categorical(
      values = "brewer.rd_yl_gn", value.na = "transparent", levels.drop = FALSE
    )
  }
  map <- tm_basemap("Esri.WorldGrayCanvas") +
    tm_shape(x, bbox = bbox) +
    tm_raster(col_alpha = 0.85, col.scale = color_scale,
      col.legend = tm_legend(
        title = if (comparison) "Favorability" else "Modeled suitability",
        position = tm_pos_out("center", "bottom", pos.h = "CENTER"),
        orientation = "landscape", na.show = FALSE
      )) +
    tm_title(title, fontface = 2,
      position = tm_pos_out("center", "top", pos.h = "left", pos.v = "BOTTOM")) +
    tm_compass(type = "8star", size = 2)
  tmap_save(map, file.path(out, filename), width = 6.5, height = 4.3,
            units = "in", dpi = 300)
}
export_map(wqp_class, "C. virginica habitat suitability (WQP MaxEnt)", "wqp-suitability.pdf")
export_map(shared_class, "C. virginica habitat suitability (shared-input MaxEnt)", "shared-suitability.pdf")
export_map(hsi_class, "C. virginica habitat suitability (HSI)", "hsi-suitability.pdf")
export_map(difference, "C. virginica habitat favorability comparison", "model-comparison.pdf", TRUE)
