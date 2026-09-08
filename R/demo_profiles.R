load_bundled_demo_profile <- function(config) {
  input_dir <- config$paths$input_dir
  paths <- file.path(input_dir, unlist(config$files, use.names = FALSE))
  assert_required_files(paths, "bundled demonstration input")
  list(
    boundary = terra::vect(file.path(input_dir, config$files$boundary)),
    initial = terra::rast(file.path(input_dir, config$files$initial_extent)),
    current = terra::rast(file.path(input_dir, config$files$current_extent)),
    potential = terra::rast(file.path(input_dir, config$files$potential_extent)),
    environmental_reference = terra::rast(file.path(input_dir, config$files$environmental_reference)),
    environmental_current = terra::rast(file.path(input_dir, config$files$environmental_current)),
    biotic_transition = terra::rast(file.path(input_dir, config$files$biotic_transition)),
    input_paths = paths,
    profile_note = "Fictional CC0 landscape generated from deterministic rules; no real location or source pixels."
  )
}

load_original_demo_profile <- function(config) {
  data_root <- resolve_data_root()
  indonesia <- file.path(data_root, "Indonesia")
  bbox <- terra::ext(unlist(config$subset_bbox_lonlat))
  boundary_ll <- terra::as.polygons(bbox, crs = "EPSG:4326")

  path <- function(...) file.path(indonesia, ...)
  input_paths <- c(
    path("MapBiomas_donwload", paste0(config$years$initial, "_coverage_lclu.tif")),
    path("MapBiomas_donwload", paste0(config$years$current, "_coverage_lclu.tif")),
    file.path(data_root, config$files$potential_extent),
    path("WTD1990_2015", config$files$environmental_reference),
    path("WTD1990_2015", config$files$environmental_current),
    path("ForestTrans", config$files$biotic_transition)
  )
  assert_required_files(input_paths, "authorized original-data demonstration input")

  crop_input <- function(file, method = "near") {
    x <- terra::crop(terra::rast(file), bbox)
    terra::project(x, config$spatial$equal_area_crs, method = method)
  }
  initial <- terra::ifel(crop_input(input_paths[[1]]) == config$classes$peat, 1, NA)
  current <- terra::ifel(crop_input(input_paths[[2]]) == config$classes$peat, 1, NA)
  current <- terra::resample(current, initial, method = "near")
  potential_raw <- crop_input(input_paths[[3]])
  potential <- terra::ifel(potential_raw %in% unlist(config$classes$potential), 1, NA)
  potential <- terra::resample(potential, initial, method = "near")
  environmental_reference <- terra::resample(crop_input(input_paths[[4]], "bilinear"), initial, method = "bilinear")
  environmental_current <- terra::resample(crop_input(input_paths[[5]], "bilinear"), initial, method = "bilinear")
  biotic_transition <- terra::resample(crop_input(input_paths[[6]]), initial, method = "near")
  boundary <- terra::project(boundary_ll, config$spatial$equal_area_crs)

  list(
    boundary = boundary, initial = initial, current = current, potential = potential,
    environmental_reference = environmental_reference,
    environmental_current = environmental_current,
    biotic_transition = biotic_transition, input_paths = input_paths,
    profile_note = paste(
      "Authorized local crop", paste(unlist(config$subset_bbox_lonlat), collapse = ","),
      "from original inputs. Outputs describe only this demonstration crop, not Inland Papua as a whole."
    )
  )
}
