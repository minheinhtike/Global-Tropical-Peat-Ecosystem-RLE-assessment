#!/usr/bin/env Rscript

failures <- character()
record_failure <- function(...) failures <<- c(failures, paste0(...))

required_paths <- c(
  "README.md", "CITATION.cff", "CONTRIBUTING.md", "config/global.yml",
  "config/ecosystem_units/indonesia.yml", "data/README.md",
  "data/metadata/data_manifest.csv", "analysis/README.md", "index.html"
)
for (path in required_paths) if (!file.exists(path)) record_failure("Missing required path: ", path)

r_files <- list.files(c("R", "analysis", "workflows"), pattern = "[.]R$", recursive = TRUE, full.names = TRUE)
for (path in r_files) {
  error <- try(parse(path), silent = TRUE)
  if (inherits(error, "try-error")) record_failure("R parse failure: ", path, " — ", conditionMessage(attr(error, "condition")))
}

if (!requireNamespace("yaml", quietly = TRUE)) {
  record_failure("Package 'yaml' is required to validate configuration.")
} else {
  yaml_files <- c(list.files(c("config", ".github"), pattern = "[.](yml|yaml)$", recursive = TRUE, full.names = TRUE), "CITATION.cff")
  for (path in yaml_files) {
    error <- try(yaml::read_yaml(path), silent = TRUE)
    if (inherits(error, "try-error")) record_failure("YAML parse failure: ", path, " — ", conditionMessage(attr(error, "condition")))
  }
}

manifest <- try(read.csv("data/metadata/data_manifest.csv", check.names = FALSE), silent = TRUE)
required_columns <- c(
  "dataset_id", "dataset_name", "description", "provider", "source_url",
  "citation", "licence", "access_class", "redistribution_allowed",
  "spatial_extent", "crs", "spatial_resolution", "temporal_extent",
  "file_format", "expected_local_path", "used_for_criterion",
  "processing_script", "notes"
)
if (inherits(manifest, "try-error")) {
  record_failure("Cannot read data manifest.")
} else {
  missing_columns <- setdiff(required_columns, names(manifest))
  if (length(missing_columns)) record_failure("Manifest columns missing: ", paste(missing_columns, collapse = ", "))
  if (anyDuplicated(manifest$dataset_id)) record_failure("Manifest dataset_id values are not unique.")
}

html_files <- c("index.html", list.files("assessments", pattern = "[.]html$", full.names = TRUE))
for (html in html_files) {
  lines <- readLines(html, warn = FALSE, encoding = "UTF-8")
  matches <- regmatches(lines, gregexpr("(?:href|src)=[\"'][^\"']+[\"']", lines, perl = TRUE))
  refs <- sub("[\"']$", "", unlist(matches), perl = TRUE)
  refs <- unique(sub("^[^=]+=[\"']", "", refs, perl = TRUE))
  refs <- refs[nzchar(refs) & !grepl("^(?:https?:|mailto:|data:|javascript:|#|//)", refs)]
  refs <- sub("[?#].*$", "", refs)
  refs <- refs[nzchar(refs)]
  targets <- file.path(dirname(html), refs)
  missing <- refs[!file.exists(targets)]
  if (length(missing)) record_failure("Broken local reference(s) in ", html, ": ", paste(head(missing, 10), collapse = ", "))
}

tracked <- system2("git", "ls-files", stdout = TRUE)
tracked <- tracked[file.exists(tracked)]
sizes <- file.info(tracked)$size
too_large <- tracked[!is.na(sizes) & sizes > 25 * 1024^2]
if (length(too_large)) record_failure("Tracked file(s) exceed 25 MiB: ", paste(too_large, collapse = ", "))

if (length(failures)) {
  cat("Repository validation failed:\n- ", paste(failures, collapse = "\n- "), "\n", sep = "")
  quit(status = 1)
}
cat("Repository validation passed for structure, R parsing, YAML, manifest, local HTML references, and tracked file size.\n")
