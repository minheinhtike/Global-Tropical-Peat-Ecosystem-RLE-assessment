# Demonstration candidate-data audit

This audit records the decision gate used before creating the lightweight workflow demonstration. It is not a licence opinion. No file from the original working archive is copied into the repository.

## Candidate inventory

| Candidate | Local characteristics inspected | Rights/provenance finding | Demonstration decision |
|---|---|---|---|
| Global Peatland Map 2.0 | Global WGS84 GeoTIFF, approximately 1 km cells, peat classes 1 and 2; local package includes a licence and 2022 documentation | CC BY-NC-SA 4.0 permits non-commercial adaptation and redistribution under share-alike with attribution | Do not bundle: global scope and licence obligations are unnecessary for a tiny software fixture |
| Indonesian ecosystem-unit boundaries | Regional shapefiles used by the assessment workflows | Redistribution terms and complete lineage are not recorded alongside the local copies | Do not copy or commit |
| MapBiomas Indonesia annual land cover | WGS84 rasters at approximately 30 m, 1990–2024; class 76 is used by the maintained extent workflow | Exact Indonesia collection/version terms were not confirmed from the local export | Do not copy or commit |
| Derived 2024 peat extent | Large WGS84 raster derived from land-cover class 76 and an ecosystem boundary | Inherits unresolved source-version and boundary-rights questions | Do not copy or commit |
| Annual WTD exports | Twenty-three annual WGS84 rasters at approximately 1 km resolution, with gaps in the nominal 1990–2015 series | Provider, units, processing history, and redistribution terms are not sufficiently documented locally | Permit read-only authorized local use only; Criterion C remains DD |
| ERA5-Land layer 4 | Annual local extracts, approximately 0.1 degree, covering 1990–2025 | The CDS catalogue is CC-BY, but the precise local extraction and processing history is incomplete | Do not bundle; retain as an original-profile diagnostic candidate |
| JRC Tropical Moist Forest transition | Large WGS84 transition raster at approximately 30 m | JRC permits reuse with source attribution, but the precise local product version and preprocessing are incomplete | Do not bundle; retain as an original-profile sensitivity input |

The local audit also reviewed the regional workflow scripts, maintained `R/` functions, rendered assessment pages, configuration files, and data manifest. The reusable software logic was separated from copied regional code in [`demo_function_crosswalk.md`](demo_function_crosswalk.md).

## Selected profiles

The bundled profile is a deterministic, fictional 80 × 60 km peat mosaic in projected EPSG:6933. Every input was generated within this repository, released under CC0-1.0, and recorded in the demonstration manifest and provenance table. It deliberately contains decline, fragmentation, disconnected patches, a missing-data block, partial environmental degradation, and several biotic transition classes.

The optional original-data profile uses a 0.15° × 0.15° crop within Inland Papua. This unit was selected after comparing five candidates because it has candidate inputs across A–D, a materially smaller footprint than Sumatra, Kalimantan, or the broad Papua unit, and fewer legacy conflicts than the very small Maluku unit. The profile reads through `PEATLAND_RLE_DATA_ROOT`, writes only to ignored demonstration outputs, and labels incomplete evidence as preliminary, sensitivity analysis, or DD.

## Rights gate outcome

Only the synthetic CC0 fixture is redistribution-ready. The original-data profile is opt-in and requires the user to hold an authorized local archive. General provider openness does not resolve the identity, version, derivation, attribution, or boundary rights of a particular local file. See [`rights_screening.csv`](../demo/data/metadata/rights_screening.csv) for the decision register and [`demo/data/README.md`](../demo/data/README.md) for provenance and regeneration instructions.
