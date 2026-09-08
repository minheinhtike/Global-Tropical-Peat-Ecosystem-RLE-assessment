assert_required_files <- function(paths, label = "input") {
  missing <- paths[!file.exists(paths)]
  if (length(missing)) {
    stop("Missing ", label, " file(s):\n", paste(missing, collapse = "\n"), call. = FALSE)
  }
  invisible(normalizePath(paths, winslash = "/", mustWork = TRUE))
}

assert_projected_metre_crs <- function(x, label = deparse(substitute(x))) {
  if (!requireNamespace("terra", quietly = TRUE)) stop("Package 'terra' is required.")
  if (terra::is.lonlat(x)) stop(label, " must use a projected CRS for planar area or grid calculations.")
  proj_string <- terra::crs(x, proj = TRUE)
  wkt <- terra::crs(x)
  uses_metres <- grepl("(?:\\+units=m(?: |$)|LENGTHUNIT\\[\"metre\")", paste(proj_string, wkt), perl = TRUE)
  if (!uses_metres) {
    stop(label, " must have metre coordinate units.")
  }
  invisible(TRUE)
}

assert_unique_ids <- function(x, label = "identifier") {
  if (anyNA(x) || any(!nzchar(x)) || anyDuplicated(x)) stop(label, " values must be present and unique.")
  invisible(TRUE)
}
