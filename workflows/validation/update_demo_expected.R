#!/usr/bin/env Rscript

status <- system2(file.path(R.home("bin"), "Rscript"), c("demo/run_demo.R", "--config", "demo/config/bundled.yml"))
if (!identical(status, 0L)) stop("Bundled demonstration failed; expected outputs were not updated.")
source_dir <- "demo/outputs/bundled"
target_dir <- "demo/expected"
files <- c("criterion_results.csv", "final_assessment.csv", "demonstration_map.png")
ok <- file.copy(file.path(source_dir, files), file.path(target_dir, files), overwrite = TRUE)
if (!all(ok)) stop("Could not copy all reviewed expected outputs.")
message("Updated reviewed expected demonstration outputs: ", paste(files, collapse = ", "))
