#!/usr/bin/env Rscript

started <- Sys.time()
args <- commandArgs(trailingOnly = TRUE)
config_path <- "demo/config/bundled.yml"
if (length(args)) {
  index <- match("--config", args)
  if (is.na(index) || index == length(args)) stop("Usage: Rscript demo/run_demo.R [--config path.yml]")
  config_path <- args[[index + 1L]]
}

required_packages <- c("terra", "yaml", "rmarkdown", "knitr")
missing_packages <- required_packages[!vapply(required_packages, requireNamespace, logical(1), quietly = TRUE)]
if (length(missing_packages)) stop("Install required package(s): ", paste(missing_packages, collapse = ", "))

suppressPackageStartupMessages(library(terra))
source(file.path("R", "utils.R"))
source(file.path("R", "data_validation.R"))
source(file.path("R", "rle_categories.R"))
source(file.path("R", "rle_workflow.R"))
source(file.path("R", "demo_profiles.R"))

root <- project_root()
config_path <- normalizePath(config_path, winslash = "/", mustWork = TRUE)
config <- yaml::read_yaml(config_path)
if (!config$profile %in% c("bundled", "original_data")) stop("profile must be bundled or original_data.")
if (config$profile == "original_data" && !nzchar(Sys.getenv("PEATLAND_RLE_DATA_ROOT"))) {
  stop("Set PEATLAND_RLE_DATA_ROOT before using the original_data profile.")
}
output_dir <- ensure_dir(file.path(root, config$paths$output_dir))

message("Loading ", config$profile, " demonstration profile...")
inputs <- if (config$profile == "bundled") load_bundled_demo_profile(config) else load_original_demo_profile(config)
spatial_objects <- inputs[c("initial", "current", "potential", "environmental_reference", "environmental_current", "biotic_transition")]
if (any(vapply(spatial_objects, terra::is.lonlat, logical(1)))) stop("All analysis rasters must be projected before assessment.")
if (terra::is.lonlat(inputs$boundary)) stop("Assessment boundary must be projected before analysis.")
if (!all(vapply(spatial_objects[-1], function(x) terra::compareGeom(inputs$initial, x, stopOnError = FALSE), logical(1)))) {
  stop("Input rasters do not share a common grid after preparation.")
}
if (!all(terra::is.valid(inputs$boundary))) stop("Assessment boundary geometry is invalid.")
assert_unique_ids(config$ecosystem$id, "ecosystem id")
if (!any(!is.na(values(inputs$current)))) stop("Current extent contains no occupied cells.")

ecosystem_id <- config$ecosystem$id
ecosystem_name <- config$ecosystem$name
profile <- config$profile
source_config <- sub(paste0("^", root, "/?"), "", config_path)
screen_status <- if (profile == "bundled") "illustrative" else "preliminary_crop"
data_status <- if (profile == "bundled") "synthetic_cc0" else "real_local_subset"
results <- list()
add <- function(row) results[[length(results) + 1L]] <<- row

initial_km2 <- calculate_area_km2(inputs$initial)
current_km2 <- calculate_area_km2(inputs$current)
potential_km2 <- calculate_area_km2(inputs$potential)
a1_decline <- calculate_percentage_decline(initial_km2, current_km2)
add(new_result_row(ecosystem_id, ecosystem_name, profile, "A", "A1", a1_decline,
  initial_extent_km2 = initial_km2, final_extent_km2 = current_km2,
  assessment_period = paste(config$years$initial, config$years$current, sep = "-"), threshold_status = "numeric_screen",
  units = "percent reduction", category = assign_category_a1_a2(a1_decline), data_status = data_status,
  method_status = screen_status, interpretation = paste0("Threshold demonstration from ", config$years$initial, " to ", config$years$current, "; not a complete formal 50-year assessment."), source_config = source_config))
add(new_result_row(ecosystem_id, ecosystem_name, profile, "A", "A2", units = "percent reduction",
  assessment_period = paste0(config$years$current, "-future"), threshold_status = "not_assessed",
  category = "DD", data_status = "data_deficient", method_status = "data_deficient",
  interpretation = "No defensible future extent scenario is supplied; no projection was invented.", source_config = source_config))
a3_decline <- calculate_percentage_decline(potential_km2, current_km2)
add(new_result_row(ecosystem_id, ecosystem_name, profile, "A", "A3_sensitivity", a3_decline,
  initial_extent_km2 = potential_km2, final_extent_km2 = current_km2,
  assessment_period = paste("potential", config$years$current, sep = "-"), threshold_status = "sensitivity_only",
  units = "percent reduction", category = assign_category_a3(a3_decline), data_status = data_status,
  method_status = "sensitivity_analysis", interpretation = "Potential extent is a sensitivity envelope, not an observed circa-1750 ecosystem baseline.", source_config = source_config))
add(new_result_row(ecosystem_id, ecosystem_name, profile, "A", "A3_formal", units = "percent reduction",
  final_extent_km2 = current_km2, assessment_period = paste("circa_1750", config$years$current, sep = "-"), threshold_status = "baseline_missing",
  category = "DD", data_status = "data_deficient", method_status = "data_deficient",
  interpretation = "Formal A3 is DD because a validated circa-1750 ecosystem distribution is absent.", source_config = source_config))

eoo <- calculate_eoo(inputs$current)
aoo <- calculate_aoo(inputs$current, inputs$boundary, config$spatial$aoo_grid_size_m)
add(new_result_row(ecosystem_id, ecosystem_name, profile, "B", "B1_numeric_screen", eoo$area_km2,
  final_extent_km2 = current_km2, assessment_period = as.character(config$years$current), threshold_status = "additional_condition_missing",
  units = "km2 EOO", category = assign_category_b1_numeric(eoo$area_km2), data_status = data_status,
  additional_conditions_met = FALSE, method_status = screen_status,
  interpretation = "Numeric EOO screen only; required additional conditions were not assessed.", source_config = source_config))
add(new_result_row(ecosystem_id, ecosystem_name, profile, "B", "B2_numeric_screen", aoo$occupied_cells,
  final_extent_km2 = current_km2, assessment_period = as.character(config$years$current), threshold_status = "additional_condition_missing",
  units = "occupied 10 x 10 km cells", category = assign_category_b2_numeric(aoo$occupied_cells), data_status = data_status,
  additional_conditions_met = FALSE, method_status = screen_status,
  interpretation = "Numeric AOO screen only; occupied-cell count does not establish a final threatened category.", source_config = source_config))
add(new_result_row(ecosystem_id, ecosystem_name, profile, "B", "B_formal", category = "DD",
  final_extent_km2 = current_km2, assessment_period = as.character(config$years$current), threshold_status = "additional_condition_missing",
  data_status = "data_deficient", additional_conditions_met = FALSE, method_status = "data_deficient",
  interpretation = "Formal Criterion B remains DD until at least one required additional condition is supported.", source_config = source_config))

reference_mean <- global(mask(inputs$environmental_reference, inputs$current), "mean", na.rm = TRUE)[1, 1]
current_mean <- global(mask(inputs$environmental_current, inputs$current), "mean", na.rm = TRUE)[1, 1]
collapse <- config$criterion_c$collapse
if (!is.null(collapse) && is.finite(collapse)) {
  severity <- calculate_relative_severity(inputs$environmental_reference, inputs$environmental_current, collapse, config$criterion_c$direction)
  severity <- mask(severity, inputs$current)
  mean_severity <- global(severity, "mean", na.rm = TRUE)[1, 1]
  extent_affected <- calculate_extent_affected(severity, inputs$current, config$criterion_c$affected_threshold_pct)
  c_category <- assign_category_c(mean_severity, extent_affected)
  add(new_result_row(ecosystem_id, ecosystem_name, profile, "C", "C1_simulated_parameters", mean_severity,
    extent_affected_pct = extent_affected, assessment_period = paste(config$years$initial, config$years$current, sep = "-"),
    threshold_status = "simulated_parameters", units = "mean relative severity percent",
    category = c_category, data_status = data_status, method_status = "illustrative",
    interpretation = paste("Reference", round(reference_mean, 3), "current", round(current_mean, 3), config$criterion_c$units, "; collapse and threshold are simulated."), source_config = source_config))
} else {
  add(new_result_row(ecosystem_id, ecosystem_name, profile, "C", "C1_diagnostic", current_mean - reference_mean,
    assessment_period = paste(config$years$initial, config$years$current, sep = "-"), threshold_status = "collapse_state_missing",
    units = config$criterion_c$units, category = "DD", data_status = "real_local_subset", method_status = "data_deficient",
    interpretation = "Observed diagnostic difference only; WTD provenance, units, sign, and collapse state are unvalidated.", source_config = source_config))
}
add(new_result_row(ecosystem_id, ecosystem_name, profile, "C", "C_formal", category = "DD",
  assessment_period = paste(config$years$initial, config$years$current, sep = "-"), threshold_status = "collapse_state_missing",
  data_status = "data_deficient", method_status = "data_deficient",
  interpretation = "Formal Criterion C remains DD; the demonstration calculation does not validate a collapse model.", source_config = source_config))

classes <- inputs$biotic_transition
cell_area <- cellSize(classes, unit = "km")
area_for <- function(values_keep) as.numeric(global(ifel(classes %in% values_keep, cell_area, NA), "sum", na.rm = TRUE)[1, 1])
native_area <- area_for(unlist(config$criterion_d$native_classes))
degraded_area <- area_for(unlist(config$criterion_d$degraded_classes))
converted_area <- area_for(unlist(config$criterion_d$converted_classes))
total_biotic_area <- native_area + degraded_area + converted_area
d_severity <- if (total_biotic_area > 0) 100 * (0.5 * degraded_area + 0.8 * converted_area) / total_biotic_area else NA_real_
d_extent <- if (total_biotic_area > 0) 100 * (degraded_area + converted_area) / total_biotic_area else NA_real_
d_category <- assign_category_d(d_severity, d_extent)
add(new_result_row(ecosystem_id, ecosystem_name, profile, "D", "D1_transition_screen", d_severity,
  extent_affected_pct = d_extent, assessment_period = paste(config$years$initial, config$years$current, sep = "-"),
  threshold_status = "illustrative_class_weights", units = "area-weighted relative severity percent",
  category = d_category, data_status = data_status, method_status = if (profile == "bundled") "illustrative" else "sensitivity_analysis",
  interpretation = paste("Native", round(native_area, 1), "km2; degraded/regrowth", round(degraded_area, 1), "km2; converted", round(converted_area, 1), "km2. Class weights are demonstrative."), source_config = source_config))
add(new_result_row(ecosystem_id, ecosystem_name, profile, "D", "D_formal", category = "DD",
  assessment_period = paste(config$years$initial, config$years$current, sep = "-"), threshold_status = "severity_model_unvalidated",
  data_status = "data_deficient", method_status = "data_deficient",
  interpretation = "Formal Criterion D remains DD; transition classes and severity weights require assessment-specific review.", source_config = source_config))

criterion_results <- do.call(rbind, results)
write.csv(criterion_results, file.path(output_dir, "criterion_results.csv"), row.names = FALSE, na = "")
demonstration_category <- synthesise_categories(criterion_results, c("illustrative", "preliminary_crop", "sensitivity_analysis"))
final_assessment <- data.frame(
  ecosystem_id, ecosystem_name, profile,
  demonstration_category,
  formal_category = if (profile == "bundled") "NE" else "DD",
  formal_status = if (profile == "bundled") "fictional ecosystem; not evaluable" else "demonstration crop; incomplete assessment",
  interpretation = "The demonstration category is a software-training result only and must not be combined with formal RLE results.",
  source_config, stringsAsFactors = FALSE
)
write.csv(final_assessment, file.path(output_dir, "final_assessment.csv"), row.names = FALSE, na = "")

input_summary <- data.frame(
  object = names(spatial_objects),
  crs = vapply(spatial_objects, function(x) crs(x, proj = TRUE), character(1)),
  resolution_x = vapply(spatial_objects, function(x) res(x)[1], numeric(1)),
  resolution_y = vapply(spatial_objects, function(x) res(x)[2], numeric(1)),
  missing_cells = vapply(spatial_objects, function(x) sum(is.na(values(x))), numeric(1)),
  stringsAsFactors = FALSE
)
write.csv(input_summary, file.path(output_dir, "input_summary.csv"), row.names = FALSE)

png(file.path(output_dir, "demonstration_map.png"), width = 1500, height = 1000, res = 160)
par(mar = c(3, 3, 4, 2))
plot(inputs$potential, col = "#d9c49c", legend = FALSE, axes = FALSE, main = paste(ecosystem_name, "— extent, EOO and AOO"))
plot(inputs$current, col = "#2f6b4f", legend = FALSE, add = TRUE)
plot(aoo$polygons, border = "#2979ff", lwd = 1.5, add = TRUE)
if (!is.null(eoo$polygon)) plot(eoo$polygon, border = "#b2182b", lwd = 2.2, add = TRUE)
plot(inputs$boundary, border = "#222222", lwd = 2.5, add = TRUE)
map_extent <- ext(inputs$boundary)
legend(xmin(map_extent) + 0.03 * (xmax(map_extent) - xmin(map_extent)), ymax(map_extent) - 0.03 * (ymax(map_extent) - ymin(map_extent)),
  c("Potential envelope", "Current extent", "Occupied AOO cells", "EOO", "Boundary"),
  fill = c("#d9c49c", "#2f6b4f", NA, NA, NA), border = c(NA, NA, "#2979ff", "#b2182b", "#222222"),
  xjust = 0, yjust = 1, bg = "white", cex = 0.72)
dev.off()

plot_rows <- criterion_results[criterion_results$method_status %in% c("illustrative", "preliminary_crop", "sensitivity_analysis"), ]
ranks <- c(LC = 1, NT = 2, VU = 3, EN = 4, CR = 5)
png(file.path(output_dir, "summary_figure.png"), width = 1400, height = 850, res = 160)
par(mar = c(7, 5, 4, 2))
labels <- sub("_.*$", "", plot_rows$subcriterion)
barplot(unname(ranks[plot_rows$category]), names.arg = labels, las = 2, axes = FALSE,
  col = "#4f8f6b", ylim = c(0, 5.4), ylab = "Illustrative threshold category rank", main = "Technical demonstration results")
axis(2, at = 1:5, labels = names(ranks), las = 1)
mtext("Not formal IUCN RLE results", side = 1, line = 5.5, col = "#b2182b", font = 2)
dev.off()

writeLines(capture.output(sessionInfo()), file.path(output_dir, "session_info.txt"))
git_commit <- tryCatch(system2("git", c("rev-parse", "--short", "HEAD"), stdout = TRUE, stderr = FALSE), error = function(e) "unavailable")
input_checksums <- tools::md5sum(inputs$input_paths)
write.csv(data.frame(path = names(input_checksums), md5 = unname(input_checksums)), file.path(output_dir, "input_checksums.csv"), row.names = FALSE)

if (isTRUE(config$report$render)) {
  if (!rmarkdown::pandoc_available()) {
    candidates <- c("/Applications/RStudio.app/Contents/Resources/app/quarto/bin/tools/aarch64", "/Applications/RStudio.app/Contents/Resources/app/quarto/bin/tools/x86_64")
    hit <- candidates[file.exists(file.path(candidates, "pandoc"))]
    if (length(hit)) Sys.setenv(RSTUDIO_PANDOC = hit[[1]])
  }
  if (!rmarkdown::pandoc_available()) stop("Pandoc is required to render the demonstration report.")
  rmarkdown::render("demo/report/demo_report.Rmd", output_file = "demo_report.html", output_dir = output_dir,
    params = list(output_dir = output_dir, profile_note = inputs$profile_note), quiet = TRUE, envir = new.env(parent = globalenv()))
}

output_files <- list.files(output_dir, full.names = TRUE)
output_files <- output_files[basename(output_files) != "output_checksums.csv"]
output_checksums <- tools::md5sum(output_files)
write.csv(data.frame(path = names(output_checksums), md5 = unname(output_checksums)), file.path(output_dir, "output_checksums.csv"), row.names = FALSE)
runtime <- as.numeric(difftime(Sys.time(), started, units = "secs"))
log_lines <- c(
  paste("start_time", format(started, tz = "UTC", usetz = TRUE)),
  paste("end_time", format(Sys.time(), tz = "UTC", usetz = TRUE)),
  paste("runtime_seconds", round(runtime, 3)), paste("profile", profile),
  paste("config", source_config), paste("git_commit", paste(git_commit, collapse = "")),
  paste("r_version", R.version.string), paste("packages", paste(required_packages, vapply(required_packages, function(x) as.character(packageVersion(x)), character(1)), sep = "=", collapse = ";")),
  paste("note", inputs$profile_note)
)
writeLines(log_lines, file.path(output_dir, "validation.log"))
message("Demonstration complete in ", round(runtime, 2), " seconds. Outputs: ", output_dir)
