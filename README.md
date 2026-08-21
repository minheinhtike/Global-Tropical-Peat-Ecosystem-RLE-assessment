# Global Tropical Peat Ecosystem RLE assessment

This repository publishes the Indonesian tropical peat-forest component of the
Global Tropical Peat Ecosystem Red List of Ecosystems (RLE) assessment. The
full-resolution source data remain in an external analysis workspace; small
synthetic example data are included so the revised Criterion A3 and Criterion C
functions can be run without private data.

## Run the public example

```r
source("R/download_data.R")
source("R/run_example.R")
```

The example is deliberately synthetic. It demonstrates the calculations and
file interfaces but is not an assessment of any real ecosystem.

## Run the full A3 and C revision

Set the authoritative data root outside the repository, then run:

```r
Sys.setenv(PEATLAND_RLE_DATA_ROOT = "/path/to/Global_PeatLand_RLE")
source("R/run_full_workflow.R")
```

Alternatively copy `config/config.example.R` to
`config/local_config.R`, edit the path, and keep the local file uncommitted.
The workflow expects the existing `Indonesia` folders and the authoritative
`GPM2022_GMC.zip` archive described in `data/README.md`.

`R/01_download_global_peatland_map.R` validates the immutable local archive,
including its SHA-256 checksum, raster metadata and class values. The producer's
current Nextcloud share does not provide a stable anonymous URL for
`download.file()`, so the script gives exact manual acquisition instructions
when the archive is absent.

The methodological audit is in
[`docs/analysis_workflow_audit.md`](docs/analysis_workflow_audit.md). Results
remain preliminary and require expert and formal IUCN RLE review.
