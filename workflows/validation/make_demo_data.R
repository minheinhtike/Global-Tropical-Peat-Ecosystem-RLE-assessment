#!/usr/bin/env Rscript

suppressPackageStartupMessages(library(terra))
source(file.path("R", "utils.R"))

set.seed(20260908)
output_dir <- ensure_dir(file.path(project_root(), "demo", "data", "input"))
template <- rast(nrows = 60, ncols = 80, xmin = 0, xmax = 80000, ymin = 0, ymax = 60000, crs = "EPSG:6933")
xy <- crds(template, df = TRUE)

ellipse <- function(cx, cy, rx, ry) ((xy$x - cx) / rx)^2 + ((xy$y - cy) / ry)^2 <= 1
potential_mask <- ellipse(38000, 31000, 33000, 23500) | ellipse(71000, 9000, 5500, 4200)
initial_mask <- ellipse(38000, 30500, 29500, 20500) | ellipse(70000, 9500, 4200, 3200)
canal <- abs(xy$x - 39000) < 2200 & xy$y > 11000 & xy$y < 50000
converted <- xy$x < 25500 & xy$y < 34000
fragment_holes <- ellipse(51000, 39000, 6500, 4500) | ellipse(32000, 17500, 3800, 3000)
current_mask <- initial_mask & !canal & !converted & !fragment_holes
current_mask <- current_mask | ellipse(8000, 50000, 2600, 2200) | ellipse(75000, 47000, 1800, 1600)

make_binary <- function(mask, name) {
  x <- template
  values(x) <- ifelse(mask, 1, NA)
  names(x) <- name
  x
}
potential <- make_binary(potential_mask, "potential_extent")
initial <- make_binary(initial_mask, "extent_1990")
current <- make_binary(current_mask, "extent_2024")

reference <- template
values(reference) <- 0.72 - 0.0000015 * xy$x + 0.025 * sin(xy$y / 7000)
reference <- mask(reference, initial)
names(reference) <- "soil_moisture_reference_m3_m3"

degradation <- 0.04 + 0.22 * (xy$x < 31000) + 0.13 * canal + 0.08 * fragment_holes
observed <- template
values(observed) <- values(reference) - degradation
missing_pattern <- xy$x > 56000 & xy$x < 60000 & xy$y > 24000 & xy$y < 39000
values(observed)[missing_pattern] <- NA
observed <- mask(observed, current)
names(observed) <- "soil_moisture_current_m3_m3"

transition <- template
transition_values <- rep(NA_integer_, ncell(template))
transition_values[initial_mask] <- 10L
transition_values[initial_mask & xy$x < 42000] <- 20L
transition_values[initial_mask & converted] <- 41L
transition_values[initial_mask & canal] <- 42L
transition_values[initial_mask & fragment_holes] <- 43L
transition_values[ellipse(51000, 39000, 3000, 2200)] <- 30L
values(transition) <- transition_values
names(transition) <- "biotic_transition_class"

boundary <- as.polygons(ext(template), crs = crs(template))
boundary$ecosystem_id <- "demo_delta_peat_mosaic"
boundary$ecosystem_name <- "Fictional Delta Peat Mosaic"
boundary$data_status <- "synthetic_cc0"

writeRaster(potential, file.path(output_dir, "potential_extent.tif"), overwrite = TRUE, gdal = c("COMPRESS=DEFLATE"))
writeRaster(initial, file.path(output_dir, "extent_1990.tif"), overwrite = TRUE, gdal = c("COMPRESS=DEFLATE"))
writeRaster(current, file.path(output_dir, "extent_2024.tif"), overwrite = TRUE, gdal = c("COMPRESS=DEFLATE"))
writeRaster(reference, file.path(output_dir, "environmental_reference.tif"), overwrite = TRUE, gdal = c("COMPRESS=DEFLATE"))
writeRaster(observed, file.path(output_dir, "environmental_current.tif"), overwrite = TRUE, gdal = c("COMPRESS=DEFLATE"))
writeRaster(transition, file.path(output_dir, "biotic_transition.tif"), overwrite = TRUE, gdal = c("COMPRESS=DEFLATE"))
writeVector(boundary, file.path(output_dir, "assessment_boundary.gpkg"), overwrite = TRUE)

cat("Deterministic fictional CC0 demonstration inputs written to", output_dir, "\n")
