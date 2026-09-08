suppressPackageStartupMessages(library(terra))

source(file.path("R", "utils.R"))

GPM2_SHA256 <- "da72ce436c852bc84f34a0fefb60ed00c5e6d74c7244fb047bbab41bbcf7e39a"
GPM2_SOURCE_PAGE <- "https://www.greifswaldmoor.de/global-peatland-database-en.html"
GPM2_DOWNLOAD_PAGE <- "https://nextcloud.uni-greifswald.de/index.php/s/s7Ln5QKxdQG5aaA"

sha256_file <- function(path) {
  executable <- Sys.which(c("shasum", "sha256sum"))
  executable <- executable[nzchar(executable)][1]
  if (is.na(executable)) {
    stop("Install shasum or sha256sum to validate the GPM2 archive checksum.")
  }
  args <- if (grepl("shasum$", executable)) c("-a", "256", path) else path
  sub("[[:space:]].*$", "", system2(executable, args, stdout = TRUE))
}

prepare_global_peatland_map <- function(
    archive = file.path(resolve_data_root(), "GPM2022_GMC.zip"),
    expected_sha256 = GPM2_SHA256) {
  if (!file.exists(archive)) {
    stop(
      "GPM2 is not present at: ", archive, "\n",
      "The producer's current Nextcloud share does not expose a stable anonymous file URL ",
      "to R's download.file(). Download the immutable archive manually from:\n",
      GPM2_DOWNLOAD_PAGE, "\n",
      "Then place it at the path above and rerun this script. Source page: ",
      GPM2_SOURCE_PAGE
    )
  }
  if (file.info(archive)$size < 1e6) stop("GPM2 archive is unexpectedly smaller than 1 MB.")

  observed_sha256 <- sha256_file(archive)
  if (!identical(tolower(observed_sha256), tolower(expected_sha256))) {
    stop("GPM2 SHA-256 mismatch. Expected ", expected_sha256, "; observed ", observed_sha256)
  }

  r <- read_gpm2_archive(archive)
  cat("Validated GPM2 archive:\n")
  cat("  SHA-256: ", observed_sha256, "\n", sep = "")
  cat("  CRS: ", crs(r, proj = TRUE), "\n", sep = "")
  cat("  Resolution (degrees): ", paste(res(r), collapse = " x "), "\n", sep = "")
  cat("  Class values: ", paste(sort(unique(values(r, na.rm = TRUE))), collapse = ", "), "\n", sep = "")
  invisible(r)
}

if (sys.nframe() == 0L) prepare_global_peatland_map()
