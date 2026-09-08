# Global Tropical Peat Ecosystem RLE Assessment

This repository contains code, documentation, synthetic examples, preliminary derived outputs, and the existing GitHub Pages website for a spatially explicit IUCN Red List of Ecosystems (RLE) assessment of tropical peat ecosystems. The implemented material currently focuses on five Indonesian ecosystem units; Africa, South America, and global synthesis remain future work.

> **Status:** preliminary research software and assessment evidence. Repository content does not constitute a formally reviewed or published IUCN assessment unless that status is explicitly confirmed.

Website: <https://minheinhtike.github.io/Global-Tropical-Peat-Ecosystem-RLE-assessment/>

## Scientific scope

The intended assessment covers reduction in distribution (Criterion A), restricted distribution using EOO and occupied 10 × 10 km cells (Criterion B), abiotic degradation (Criterion C), and biotic disruption (Criterion D). The current maintained revision implements an A3 potential-extent sensitivity and Criterion C diagnostics. Formal A3 and C1–C3 are Data Deficient pending suitable reference states, provenance, units, and collapse models. A1/A2/B/D values in the integrated summary are retained legacy results and require a clean rerun and review.

## Repository organization

- `R/`: reusable functions only.
- `analysis/`: ordered analysis entry points and execution guidance.
- `config/`: tracked, machine-readable parameters and stable ecosystem IDs.
- `data/metadata/`: provenance and publication-review metadata.
- `data/example/`: small CC0 synthetic fixtures; full data are not included.
- `outputs/`: preliminary derived tables and figures approved for the current website.
- `workflows/`: data preparation and validation utilities.
- `index.Rmd`, `index.html`, `assessments/`, `images/`: existing root-served GitHub Pages site.
- `site/`: build and preservation notes.
- `docs/`: audit, migration, and scientific workflow documentation.

## Software and setup

R 4.6.0 was available during the repository audit. The current scripts use `terra`, `ggplot2`, `sf`, `yaml`, `testthat`, and `rmarkdown`; legacy regional reports additionally reference `exactextractr`, `tidyverse`, `redlistr`, `tidyterra`, `ggspatial`, `knitr`, `kableExtra`, and `DiagrammeR`.

No reviewed `renv.lock` exists yet, and `renv` was not installed in the audited environment. Create and review the lockfile only after the authoritative workflow and package set are agreed; collaborators will then restore it with `renv::restore()`.

Open `Global-Tropical-Peat-Ecosystem-RLE-assessment.Rproj` or start R in the repository root. Do not enable workspace restore/save.

## Data access

Full-resolution source data remain outside Git. Authorized users set the preserved external workspace as follows:

```sh
export PEATLAND_RLE_DATA_ROOT="/path/to/Global_PeatLand_RLE"
```

Alternatively, copy `config/config.example.R` to ignored `config/local_config.R` and edit it locally. See `data/README.md` and `data/metadata/data_manifest.csv` for expected paths, evidence, licence gaps, and redistribution status. Presence in the original workspace is not evidence that a dataset can be published.

## Run the workflow

### Quick demonstration

Run the complete lightweight A–D teaching workflow with bundled fictional CC0 data:

```sh
Rscript demo/run_demo.R
```

It requires no OneDrive access, credentials, or network connection and produces maps, tables, synthesis, checksums, logs, and an HTML report. See the [demonstration guide](demo/README.md). Its outputs are illustrative and are not formal IUCN RLE results.

### Maintained assessment workflow

Data-free smoke test:

```sh
Rscript analysis/00_setup/01_run_example.R
Rscript tests/testthat.R
```

Maintained full-data sequence:

```sh
Rscript analysis/02_criterion_A/A3_historical_decline/01_run_criterion_a3.R
Rscript analysis/04_criterion_C/01_run_criterion_c.R
Rscript analysis/06_final_assessment/01_build_summary.R
```

The last command integrates legacy A1/A2/B/D values; it is not a fresh full assessment. Read `analysis/README.md` and `docs/repository_audit.md` before interpreting outputs.

## Website

Pages appears to be served from the repository root. Preserve `index.html`, `assessments/`, and public URLs until GitHub settings confirm otherwise. Preview without overwriting the published HTML:

```sh
Rscript -e 'rmarkdown::run("index.Rmd", shiny_args = list(launch.browser = TRUE))'
```

A static rebuild (`rmarkdown::render("index.Rmd")`) overwrites `index.html`; use it only after reviewing changed inputs and outputs.

## Limitations, contribution, and attribution

Current gaps include incomplete WTD provenance and units, absent ERA5-Land layers 2/3, no defensible circa-1750 baseline, incomplete Criterion B additional-condition evidence, conflicting legacy outputs, and no end-to-end fresh run of all criteria. See the audit for details.

Contributions should follow `CONTRIBUTING.md`. Cite this repository using `CITATION.cff` after confirming contributor order and release metadata, and separately cite every source dataset according to its provider. No repository-wide licence has been selected: code, documentation, third-party data, derived products, and IUCN names or marks may have different rights. Publication and redistribution therefore require review.
