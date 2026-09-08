# Purpose: run the Criterion A3 potential-extent sensitivity analysis.
# Inputs: GPM2 archive, 2024 ecosystem extent, and five regional boundaries.
# Outputs: outputs/tables/criterion_A3_*.csv and outputs/figures/criterion_A3_*.png.
# Dependencies: terra, ggplot2, R/utils.R, R/criterion_A3.R.
# Expected CRS/resolution: WGS84 GPM2 (~1 km); current extent (~30 m).
# Assessment period: historical proxy versus 2024; formal A3 remains DD.
# Maintainer: repository maintainers. Last substantive update: 2026-08-21.
# Run: Rscript analysis/02_criterion_A/A3_historical_decline/01_run_criterion_a3.R
source(file.path("R", "utils.R"))
source(file.path("R", "criterion_A3.R"))
run_criterion_A3()
