# Purpose: combine revised A3/C results with explicitly retained legacy results.
# Inputs: data/legacy_criterion_results.csv and criterion A3/C result tables.
# Output: outputs/tables/assessment_results.csv and assessment_summary.csv.
# Dependencies: base R, R/utils.R, R/build_summary.R.
# CRS/resolution: not applicable (tabular integration).
# Assessment period: mixed; see input criterion tables.
# Maintainer: repository maintainers. Last substantive update: 2026-08-21.
# Run: Rscript analysis/06_final_assessment/01_build_summary.R
source(file.path("R", "utils.R"))
source(file.path("R", "build_summary.R"))
run_assessment_summary()
