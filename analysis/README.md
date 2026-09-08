# Analysis execution order

The current repository contains a maintained A3/C revision plus explicitly labelled legacy A1/A2/B/D results. It is not yet a complete, freshly rerun global assessment.

1. Restore packages after `renv.lock` has been created and reviewed; until then install the packages listed in the main README.
2. Set `PEATLAND_RLE_DATA_ROOT` to the preserved external workspace.
3. Validate or acquire inputs described in `data/metadata/data_manifest.csv`.
4. Run `Rscript analysis/02_criterion_A/A3_historical_decline/01_run_criterion_a3.R`.
5. Run `Rscript analysis/04_criterion_C/01_run_criterion_c.R`.
6. Run `Rscript analysis/06_final_assessment/01_build_summary.R` only with the understanding that it integrates retained legacy A1/A2/B/D values.
7. Render `index.Rmd` only after reviewing any changed results.

For a data-free smoke test without touching tracked fixtures, run:

```sh
PEATLAND_RLE_EXAMPLE_OUTPUT_DIR="$(mktemp -d)" Rscript analysis/00_setup/01_run_example.R
```

Empty criterion directories mark planned work and are documented here rather than populated with placeholder scripts.
