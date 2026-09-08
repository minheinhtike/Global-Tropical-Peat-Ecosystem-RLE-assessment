# Purpose: orchestrate the maintained A3/C revision and preliminary summary.
# Inputs: external data root documented in data/metadata/data_manifest.csv.
# Outputs: criterion A3/C and integrated preliminary output tables and figures.
# Dependencies: terra, ggplot2, reusable functions under R/.
# Expected CRS/resolution: see the called criterion scripts and manifest.
# Assessment period: mixed 1990-2025 plus A3 potential-extent proxy.
# Maintainer: repository maintainers. Last substantive update: 2026-08-21.
# Run: Rscript analysis/00_setup/02_run_full_workflow.R
source(file.path("R", "utils.R"))
source(file.path("R", "criterion_A3.R"))
source(file.path("R", "criterion_C.R"))
source(file.path("R", "build_summary.R"))

data_root <- resolve_data_root()
message("Running the Criterion A3 revision...")
a3_results <- run_criterion_A3(data_root = data_root)
message("Running the Criterion C technical reassessment...")
c_results <- run_criterion_C(data_root = data_root)
message("Integrating revised results with retained A1/A2, B and D results...")
assessment_summary <- run_assessment_summary()
message("Revision workflow complete. Outputs are under outputs/tables and outputs/figures.")
