# Lightweight RLE workflow demonstration

This bundle teaches how spatial inputs move through validation, ecosystem-extent preparation, Criteria A–D, status-aware synthesis, mapping, checksums, and reporting. It is not a CRAN package and it does not produce a formal IUCN Red List of Ecosystems assessment.

> **This is a technical demonstration of the Global Tropical Peat Ecosystem RLE workflow. Its outputs are illustrative or preliminary and do not constitute a formally reviewed IUCN Red List of Ecosystems assessment.**

## Quick start

From the repository root:

```sh
Rscript demo/run_demo.R
```

The same run can be requested explicitly:

```sh
Rscript demo/run_demo.R --config demo/config/bundled.yml
```

Typical audited runtime is under 5 seconds with about 250 MB maximum resident memory; allow up to 1–3 minutes on slower machines. Execution is deterministic and needs no network, credentials, or original workspace.

## Requirements

Install R and the R packages `terra`, `yaml`, `rmarkdown`, and `knitr`. A Pandoc installation is required for the HTML report; RStudio includes one. Run from the repository root so project-relative paths resolve consistently.

## Bundled profile

The fictional **Delta Peat Mosaic** is an 80 × 60 km landscape in EPSG:6933 at 1 km resolution. Its seven CC0 inputs were generated from deterministic equations and do not reproduce a real geometry or source pixel. They include an assessment boundary, potential envelope, 1990 and 2024 extent states, reference/current soil-moisture surfaces, missing environmental cells, and biotic-transition classes.

The fixture tests partial decline, fragmentation, isolated patches, EOO versus AOO, degradation over part of the extent, differentiated transition classes, DD propagation, and status-aware final synthesis.

## Outputs

Ignored runtime files are written to `demo/outputs/bundled/`:

- `criterion_results.csv` and `final_assessment.csv`
- `demonstration_map.png` and `summary_figure.png`
- `demo_report.html`
- `input_summary.csv`, input/output checksums, validation log, and session information

Reviewed reference CSVs and the representative fictional map are under `demo/expected/` for tests and website source. They remain technical-demo artifacts.

## Authorized original-data profile

This optional profile selects a documented 0.15° × 0.15° crop inside the Inland Papua assessment envelope. Inland Papua was chosen because all A–D candidate input types exist, it has the smallest mapped current extent among the five units, and it is already connected to maintained workflows. The crop reduces processing cost and must not be presented as the whole ecosystem.

Comparison used for selection:

| Unit | Audited current extent (km²) | Candidate A–D inputs | Demo suitability |
|---|---:|---|---|
| Sumatra | 14,285.93 | complete candidate set | larger and heavily transformed |
| Kalimantan | 39,165.77 | complete candidate set | larger processing footprint |
| Maluku | 83.14 | candidate set present | very small/fragmented and legacy conflicts |
| Papua | 42,894.14 | candidate set present | broad unit and incomplete legacy result |
| Inland Papua | 7,006.59 | complete candidate set | selected: bounded, covered, smaller |

Copy the tracked example before any local adjustment:

```sh
cp demo/config/original_data.example.yml demo/config/original_data.local.yml
export PEATLAND_RLE_DATA_ROOT="/path/to/Global_PeatLand_RLE"
Rscript demo/run_demo.R --config demo/config/original_data.local.yml
```

The local configuration and all `demo/outputs/` products are ignored. Inputs remain in the original workspace. A1 is a preliminary crop calculation; A2 is DD; A3 is proxy sensitivity with formal DD; B reports numeric screens separately from unassessed additional conditions; C remains DD because WTD units and collapse state are unresolved; D is sensitivity evidence based on a legacy class mapping.

## Status fields

- `formal`: suitable only when all evidence and review requirements are met; none are claimed here.
- `preliminary_crop`: real local input used for a limited demonstration crop.
- `sensitivity_analysis`: threshold response to a proxy or provisional assumption.
- `illustrative`: synthetic calculation that tests software behavior.
- `data_deficient`: a required input, state, or justification is absent.
- `NE`: not evaluated; used for the fictional ecosystem's formal status.

Never merge an illustrative demonstration category into a real assessment table.

## Data rights and provenance

No original data are distributed. The bundled fixture is CC0-1.0. See `data/metadata/rights_screening.csv`, `demo_data_manifest.csv`, `data_dictionary.csv`, and `provenance.csv`. General provider openness did not override unresolved local product version, processing history, attribution, or boundary rights.

## Cleaning and troubleshooting

Remove generated output safely with:

```sh
Rscript demo/clean_demo.R
```

If an input is missing, regenerate only the bundled fixture with `Rscript workflows/validation/make_demo_data.R`. If report rendering says Pandoc is unavailable, run from RStudio or install Pandoc. If the original-data profile fails, confirm `PEATLAND_RLE_DATA_ROOT`, local filenames, and access permissions; do not move source data into the repository to work around the error.

## Structure

`config/` selects the profile, `data/input/` contains only CC0 fixtures, `data/metadata/` records rights and schema, `report/` contains the report source, `expected/` contains reviewed regression references, and ignored `outputs/` contains each run.
