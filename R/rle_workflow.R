calculate_percentage_decline <- function(initial_extent_km2, final_extent_km2) {
  if (any(!is.finite(c(initial_extent_km2, final_extent_km2))) || initial_extent_km2 <= 0 || final_extent_km2 < 0) return(NA_real_)
  100 * (initial_extent_km2 - final_extent_km2) / initial_extent_km2
}

calculate_area_km2 <- function(x) {
  if (!requireNamespace("terra", quietly = TRUE)) stop("Package 'terra' is required.")
  if (inherits(x, "SpatVector")) return(as.numeric(terra::expanse(x, unit = "km", transform = TRUE)))
  if (!inherits(x, "SpatRaster")) stop("x must be a terra SpatRaster or SpatVector.")
  present <- terra::ifel(is.na(x[[1]]), NA, 1)
  as.numeric(terra::global(terra::cellSize(present, unit = "km") * present, "sum", na.rm = TRUE)[1, 1])
}

calculate_eoo <- function(current_extent) {
  if (!inherits(current_extent, "SpatRaster")) stop("current_extent must be a SpatRaster.")
  points <- terra::as.points(current_extent[[1]], values = FALSE, na.rm = TRUE)
  if (nrow(points) < 3L) return(list(polygon = NULL, area_km2 = NA_real_))
  polygon <- terra::convHull(points)
  list(polygon = polygon, area_km2 = sum(calculate_area_km2(polygon)))
}

calculate_aoo <- function(current_extent, boundary, grid_size_m = 10000) {
  if (terra::is.lonlat(current_extent)) stop("AOO requires a projected CRS.")
  points <- terra::as.points(current_extent[[1]], values = FALSE, na.rm = TRUE)
  grid <- terra::rast(terra::ext(boundary), resolution = grid_size_m, crs = terra::crs(current_extent))
  occupied <- terra::rasterize(points, grid, field = 1, background = NA, fun = "max")
  occupied_cells <- as.integer(terra::global(!is.na(occupied), "sum", na.rm = TRUE)[1, 1])
  occupied_polygons <- terra::as.polygons(occupied, values = FALSE, na.rm = TRUE)
  list(raster = occupied, polygons = occupied_polygons, occupied_cells = occupied_cells, area_km2 = occupied_cells * (grid_size_m / 1000)^2)
}

calculate_relative_severity <- function(reference, observed, collapse, direction = c("decrease", "increase")) {
  direction <- match.arg(direction)
  denominator <- if (direction == "decrease") reference - collapse else collapse - reference
  numerator <- if (direction == "decrease") reference - observed else observed - reference
  out <- 100 * numerator / denominator
  out[!is.finite(out)] <- NA_real_
  out
}

calculate_extent_affected <- function(severity, ecosystem_extent, threshold_pct = 30) {
  valid <- !is.na(ecosystem_extent)
  affected <- terra::ifel(valid & severity >= threshold_pct, 1, NA)
  total <- calculate_area_km2(ecosystem_extent)
  if (!is.finite(total) || total <= 0) return(NA_real_)
  100 * calculate_area_km2(affected) / total
}

synthesise_categories <- function(results, eligible_status = c("formal", "preliminary", "illustrative")) {
  ranks <- c(DD = 0L, NE = 0L, LC = 1L, NT = 2L, VU = 3L, EN = 4L, CR = 5L, CO = 6L)
  keep <- results$method_status %in% eligible_status & results$category %in% names(ranks) & !results$category %in% c("DD", "NE")
  if (!any(keep)) return("DD")
  categories <- results$category[keep]
  categories[[which.max(ranks[categories])]]
}

new_result_row <- function(ecosystem_id, ecosystem_name, profile, criterion, subcriterion,
                           estimate = NA_real_, lower_bound = NA_real_, upper_bound = NA_real_,
                           initial_extent_km2 = NA_real_, final_extent_km2 = NA_real_,
                           extent_affected_pct = NA_real_, assessment_period = NA_character_,
                           threshold_status = NA_character_,
                           units = NA_character_, category = "DD", data_status = "data_deficient",
                           additional_conditions_met = NA, method_status = "data_deficient",
                           interpretation, source_config) {
  data.frame(
    ecosystem_id, ecosystem_name, profile, criterion, subcriterion,
    estimate, lower_bound, upper_bound, initial_extent_km2, final_extent_km2,
    extent_affected_pct, assessment_period, threshold_status, units, category, data_status,
    additional_conditions_met, method_status, interpretation, source_config,
    stringsAsFactors = FALSE
  )
}
