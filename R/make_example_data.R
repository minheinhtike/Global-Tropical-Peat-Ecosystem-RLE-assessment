suppressPackageStartupMessages({
  library(terra)
})

source(file.path("R", "utils.R"))
example_dir <- ensure_dir(file.path(project_root(), "data", "example"))

template <- rast(nrows = 20, ncols = 20, xmin = 0, xmax = 20000, ymin = 0, ymax = 20000, crs = "EPSG:6933")
xy <- crds(template, df = TRUE)

historical <- template
values(historical) <- ifelse(
  (xy$x - 10000)^2 + (xy$y - 10000)^2 < 8500^2,
  ifelse(xy$x < 6500 | xy$y > 15000, 2, 1), NA
)
names(historical) <- "gpm2_proxy_class"

current <- template
values(current) <- ifelse(
  (xy$x - 10500)^2 + (xy$y - 9500)^2 < 5200^2 & !(xy$x < 7000 & xy$y > 11000),
  1, NA
)
names(current) <- "current_extent"

sm <- c(template, template)
values(sm[[1]]) <- 0.52 - 0.000003 * xy$x
values(sm[[2]]) <- values(sm[[1]]) - ifelse(!is.na(values(current)), 0.06, 0.01)
names(sm) <- c("reference", "observed")

boundary <- as.polygons(ext(template), crs = crs(template))
boundary$ecosystem <- "Synthetic peat ecosystem example"

writeRaster(historical, file.path(example_dir, "historical_peat_proxy.tif"), overwrite = TRUE)
writeRaster(current, file.path(example_dir, "current_extent.tif"), overwrite = TRUE)
writeRaster(sm, file.path(example_dir, "soil_moisture_example.tif"), overwrite = TRUE)
writeVector(boundary, file.path(example_dir, "ecosystem_boundary.gpkg"), overwrite = TRUE)

message("Synthetic example data written to data/example.")
