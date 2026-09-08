# Purpose: generate Criterion C diagnostics and formal DD results.
# Inputs: 2024 ecosystem extent, annual WTD exports, annual ERA5-Land L4 exports.
# Outputs: outputs/tables/criterion_C_*.csv and outputs/figures/criterion_C_*.png.
# Dependencies: terra, ggplot2, R/utils.R, R/criterion_C.R.
# Expected CRS/resolution: geographic WTD (~1 km), ERA5-Land (~0.1 degree).
# Assessment period: available 1990-2025 diagnostics; formal C1-C3 remain DD.
# Maintainer: repository maintainers. Last substantive update: 2026-08-21.
# Run: Rscript analysis/04_criterion_C/01_run_criterion_c.R
source(file.path("R", "utils.R"))
source(file.path("R", "criterion_C.R"))
run_criterion_C()
