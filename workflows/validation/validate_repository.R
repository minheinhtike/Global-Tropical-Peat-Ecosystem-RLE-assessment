#!/usr/bin/env Rscript

failures <- character()
record_failure <- function(...) failures <<- c(failures, paste0(...))

required_paths <- c(
  "README.md", "CITATION.cff", "CONTRIBUTING.md", "config/global.yml",
  "config/ecosystem_units/indonesia.yml", "data/README.md",
  "data/metadata/data_manifest.csv", "analysis/README.md", "index.html",
  "demo/README.md", "demo/run_demo.R", "demo/clean_demo.R",
  "demo/config/bundled.yml", "demo/report/demo_report.Rmd",
  "demo/data/metadata/demo_data_manifest.csv",
  "demo/data/metadata/rights_screening.csv",
  "demo/data/metadata/input_checksums.csv",
  "demo/expected/criterion_results.csv",
  "demo/expected/final_assessment.csv",
  "demo/expected/demonstration_map.png"
)
for (path in required_paths) if (!file.exists(path)) record_failure("Missing required path: ", path)

r_files <- list.files(c("R", "analysis", "workflows", "demo"), pattern = "[.]R$", recursive = TRUE, full.names = TRUE)
for (path in r_files) {
  error <- try(parse(path), silent = TRUE)
  if (inherits(error, "try-error")) record_failure("R parse failure: ", path, " — ", conditionMessage(attr(error, "condition")))
}

if (!requireNamespace("yaml", quietly = TRUE)) {
  record_failure("Package 'yaml' is required to validate configuration.")
} else {
  yaml_files <- c(list.files(c("config", ".github", "demo/config"), pattern = "[.](yml|yaml)$", recursive = TRUE, full.names = TRUE), "CITATION.cff")
  for (path in yaml_files) {
    error <- try(yaml::read_yaml(path), silent = TRUE)
    if (inherits(error, "try-error")) record_failure("YAML parse failure: ", path, " — ", conditionMessage(attr(error, "condition")))
  }
}

demo_manifest <- try(read.csv("demo/data/metadata/demo_data_manifest.csv", check.names = FALSE), silent = TRUE)
demo_manifest_columns <- c(
  "dataset_id", "filename", "role", "data_type", "crs", "resolution",
  "temporal_label", "licence", "redistribution", "generated_by", "notes"
)
if (inherits(demo_manifest, "try-error")) {
  record_failure("Cannot read demonstration data manifest.")
} else {
  missing_columns <- setdiff(demo_manifest_columns, names(demo_manifest))
  if (length(missing_columns)) record_failure("Demonstration manifest columns missing: ", paste(missing_columns, collapse = ", "))
  if (anyDuplicated(demo_manifest$dataset_id)) record_failure("Demonstration manifest dataset_id values are not unique.")
  demo_inputs <- file.path("demo/data/input", demo_manifest$filename)
  missing_inputs <- demo_manifest$filename[!file.exists(demo_inputs)]
  if (length(missing_inputs)) record_failure("Demonstration input(s) missing: ", paste(missing_inputs, collapse = ", "))
  if (any(demo_manifest$licence != "CC0-1.0")) record_failure("All bundled demonstration inputs must be declared CC0-1.0.")
  if (any(tolower(demo_manifest$redistribution) != "yes")) record_failure("All bundled demonstration inputs must permit redistribution.")
}

demo_checksums <- try(read.csv("demo/data/metadata/input_checksums.csv", check.names = FALSE), silent = TRUE)
if (inherits(demo_checksums, "try-error")) {
  record_failure("Cannot read demonstration input checksums.")
} else {
  for (i in seq_len(nrow(demo_checksums))) {
    path <- demo_checksums$path[[i]]
    expected <- demo_checksums$checksum[[i]]
    if (identical(demo_checksums$algorithm[[i]], "MD5") && file.exists(path) &&
        !identical(unname(tools::md5sum(path)), expected)) {
      record_failure("Demonstration checksum mismatch: ", path)
    }
  }
}

criterion_results <- try(read.csv("demo/expected/criterion_results.csv", check.names = FALSE), silent = TRUE)
required_result_columns <- c(
  "ecosystem_id", "profile", "criterion", "subcriterion", "estimate",
  "initial_extent_km2", "final_extent_km2", "extent_affected_pct",
  "assessment_period", "threshold_status", "category", "data_status",
  "additional_conditions_met", "method_status", "interpretation"
)
if (inherits(criterion_results, "try-error")) {
  record_failure("Cannot read expected demonstration criterion results.")
} else {
  missing_columns <- setdiff(required_result_columns, names(criterion_results))
  if (length(missing_columns)) record_failure("Expected result columns missing: ", paste(missing_columns, collapse = ", "))
  required_subcriteria <- c(
    "A1", "A2", "A3_sensitivity", "A3_formal", "B1_numeric_screen",
    "B2_numeric_screen", "B_formal", "C1_simulated_parameters", "C_formal",
    "D1_transition_screen", "D_formal"
  )
  if (!all(required_subcriteria %in% criterion_results$subcriterion)) {
    record_failure("Expected demonstration results do not cover all required A-D screens and formal-status rows.")
  }
}

final_assessment <- try(read.csv("demo/expected/final_assessment.csv", check.names = FALSE), silent = TRUE)
if (inherits(final_assessment, "try-error") || nrow(final_assessment) != 1L) {
  record_failure("Expected demonstration final assessment must contain exactly one row.")
} else if (!identical(final_assessment$formal_category[[1]], "NE")) {
  record_failure("Fictional bundled demonstration must retain formal category NE.")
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
