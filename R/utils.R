project_root <- function() {
  wd <- normalizePath(getwd(), winslash = "/", mustWork = TRUE)
  candidates <- unique(c(wd, dirname(wd), dirname(dirname(wd))))
  hit <- candidates[file.exists(file.path(candidates, "Global-Tropical-Peat-Ecosystem-RLE-assessment.Rproj"))]
  if (!length(hit)) {
    stop("Run from the repository root or one of its immediate subdirectories.")
  }
  hit[[1]]
}

resolve_data_root <- function(required = TRUE) {
  root <- Sys.getenv("PEATLAND_RLE_DATA_ROOT", unset = "")
  local_config <- file.path(project_root(), "config", "local_config.R")

  if (!nzchar(root) && file.exists(local_config)) {
    env <- new.env(parent = emptyenv())
    sys.source(local_config, envir = env)
    if (exists("PEATLAND_RLE_DATA_ROOT", envir = env, inherits = FALSE)) {
      root <- get("PEATLAND_RLE_DATA_ROOT", envir = env)
    }
  }

  if (!nzchar(root)) {
    if (required) {
      stop(
        "Set PEATLAND_RLE_DATA_ROOT or create config/local_config.R from ",
        "config/config.example.R."
      )
    }
    return(NA_character_)
  }

  root <- normalizePath(root, winslash = "/", mustWork = required)
  if (required && !dir.exists(file.path(root, "Indonesia"))) {
    stop("Configured data root does not contain the expected Indonesia folder: ", root)
  }
  root
}

ensure_dir <- function(path) {
  if (!dir.exists(path)) dir.create(path, recursive = TRUE, showWarnings = FALSE)
  normalizePath(path, winslash = "/", mustWork = TRUE)
}

assign_category_A3 <- function(decline_pct) {
  if (length(decline_pct) != 1L || is.na(decline_pct) || !is.finite(decline_pct)) return("DD")
  if (decline_pct >= 90) return("CR")
  if (decline_pct >= 70) return("EN")
  if (decline_pct >= 50) return("VU")
  "LC"
}

extract_year <- function(path) {
  hit <- regmatches(basename(path), regexpr("(19|20)[0-9]{2}", basename(path)))
  suppressWarnings(as.integer(hit))
}

read_gpm2_archive <- function(archive, extraction_dir = tempfile("gpm2_")) {
  if (!file.exists(archive)) stop("GPM2 archive not found: ", archive)
  if (file.info(archive)$size < 1e6) stop("GPM2 archive is unexpectedly small: ", archive)

  dir.create(extraction_dir, recursive = TRUE, showWarnings = FALSE)
  utils::unzip(archive, exdir = extraction_dir)
  nested <- list.files(extraction_dir, pattern = "GLOpeat.*[.]zip$", full.names = TRUE)
  if (length(nested) != 1L) stop("Expected one nested GPM2 raster archive.")
  utils::unzip(nested, exdir = extraction_dir)
  tif <- list.files(extraction_dir, pattern = "peatGPA22WGS_2cl[.]tif$", full.names = TRUE)
  if (length(tif) != 1L) stop("Could not locate the GPM2 two-class GeoTIFF.")

  raster <- terra::rast(tif)
  values <- sort(unique(terra::values(raster, na.rm = TRUE)))
  if (!setequal(as.numeric(values), c(1, 2))) stop("Unexpected GPM2 class values: ", paste(values, collapse = ", "))
  if (!terra::is.lonlat(raster)) stop("Expected GPM2 in geographic WGS84 coordinates.")
  raster
}

normalise_ecosystem_name <- function(x) {
  out <- sub("Tropical Peat Forest Ecosystem of ", "", x, fixed = TRUE)
  out <- sub("Tropical Inland Peat Forest Ecosystem of Papua", "Inland Papua", out, fixed = TRUE)
  out <- sub("Sumatera", "Sumatra", out, fixed = TRUE)
  out
}

rle_category_rank <- function(x) {
  ranks <- c(DD = 0L, LC = 1L, NT = 2L, VU = 3L, EN = 4L, CR = 5L, CO = 6L)
  unname(ranks[x])
}
