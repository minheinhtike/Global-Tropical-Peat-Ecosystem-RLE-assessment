# Analysis workflow audit

Audit date: 21 August 2026. Primary authority: *Guidelines for the
application of IUCN Red List of Ecosystems Categories and Criteria*, version
2.0 (IUCN, 2024).

## Workspaces inspected

The authoritative workspace is the external `Global_PeatLand_RLE` directory.
The public repository originally contained only `index.Rmd`, rendered HTML,
five rendered regional reports, and one monolithic
`scripts/Work_Flows_and_Assessment.R`. The authoritative workspace additionally
contains annual MapBiomas rasters (1990–2024), five regional polygon layers,
annual WTD exports, annual ERA5-Land Layer 4 exports, JRC Tropical Moist Forest
transition data, Global Mangrove Watch data, GPM2, regional Rmd files, and a
newer `Global Peatland RLE Assessment - Indonesia Case/run_assessments.R`.

There is no `renv` environment. Dependencies are installed from the user's
system library. The revised workflow uses `terra` and `ggplot2` for full-data
steps and the public example.

## Ecosystem units and distribution inputs

| Unit | Geographic scope layer | Scope-layer CRS | 2024 current extent (km²) | Current distribution input |
|---|---|---|---:|---|
| Sumatra | `Regional_Shp/Sumatra.shp` | EPSG:4326 | 14,285.93 | MapBiomas Indonesia 2024 class 76, derived `peatland_shp/2024_co1.shp` |
| Kalimantan | `Regional_Shp/Kalimantan.shp` | EPSG:4326 | 39,165.77 | Same |
| Maluku | `Regional_Shp/Maluku.shp` | EPSG:4326 | 83.14 | Same |
| Papua | `Regional_Shp/Papua.shp` | EPSG:4326 | 42,894.14 | Same |
| Inland Papua | `Regional_Shp/Inland_Papua.shp` | EPSG:4326 | 7,006.59 | Same |

Current areas were recalculated geodesically from the 2024 class-76 polygon
derivative. The regional scope polygons cover much larger environmental or
geographic envelopes than the mapped current ecosystem and must not themselves
be treated as ecosystem extent.

## Criterion A before revision

- A1 and A2b use annual MapBiomas Indonesia class 76 from 1990–2024.
- The cleaner private runner derives a constant proportional annual rate from
  the 1990 and 2024 endpoints and standardises it to past and future 50-year
  windows. The public monolithic script describes `redlistr::getDeclineStats`
  and `extrapolateEstimate`, but is hard-coded to Sumatra and Windows paths.
- A3 is set to `NA`/DD in the executable code. A separate D3 block contains an
  unsupported `historical_total_area <- 50000` placeholder.
- The public website already claimed that peat soil was an historical baseline,
  although no A3 calculation supported that statement.
- Output/category summaries conflict between the website, rendered regional
  reports, and the newer private runner. Those legacy categories must be
  treated as preliminary until A1/A2/B/D are rerun from one canonical workflow.

## Criterion B before revision

- B1 uses a minimum convex polygon/EOO built from the 2024 class-76 extent.
- B2 uses occupied 10 × 10 km cells (100 km²) after projection to EPSG:6933.
- The code applies numeric EOO/AOO thresholds directly but does not implement
  the additional B1/B2 condition concerning continuing decline, threatening
  processes, or restricted locations. A numeric threshold alone is therefore
  insufficient for a final threatened B classification.

## Criterion C before revision

### WTD

- Files: 23 annual rasters in the nominal 1990–2015 period; 2004, 2006 and 2008
  are absent.
- Grid: EPSG:4326, approximately 30 arc-seconds (0.008983 degrees).
- Embedded band metadata contain no variable source, unit or sign convention.
- Positive numbers are interpreted as water-table depth below the surface and
  negative numbers as water above the surface. The grid, time coverage and
  value magnitudes resemble metre-scale GLOBGM output, but this cannot be
  independently verified from the exports. The older project narrative instead
  treated the values as centimetres.
- The code uses collapse = `100`, while the website calls that value 1 m below
  surface. If the native raster is in metres, this is a factor-100 unit error;
  if a centimetre conversion occurred, it is undocumented. In either case the
  workflow also fails to establish 1 m as a universal ecosystem-collapse state.
- C1 predicts 1965 from a record beginning in 1990. C2 predicts 2065. C3 merely
  compares 1990 and 2015, so it is not a since-c.1750 assessment.
- Severity is clamped to 0–100 before sign, denominator, or threshold problems
  are diagnosed.

### ERA5-Land

- Only annual mean volumetric soil water Layer 4 files are present, 1990–2025.
- Layer 4 represents 100–289 cm, not the shallow or main root-zone layers.
- The existing collapse value `0.15 m³ m⁻³` is not supported in the project as
  a universal tropical-peat ecosystem-collapse state.
- Layers 2 (7–28 cm), 3 (28–100 cm), monthly/dry-season metrics, and a
  depth-weighted L2–L3 diagnostic are absent and cannot be compared
  quantitatively without acquiring new source data.
- Annual Layer 4 means can obscure dry-season shallow-peat drying, fire risk,
  and vegetation stress. They are retained only as secondary diagnostics.

The revised decision is to retain WTD as the ecologically preferred primary
diagnostic, but classify C1, C2 and C3 as DD until source/unit provenance and a
defensible reference–collapse model are validated. This avoids inventing a
collapse threshold or selecting an ERA5 layer because it produces a stronger
signal.

## Criterion D before revision

Criterion D uses JRC Tropical Moist Forest transition classes. Classes 41–43
are assigned at least 80% relative severity and classes 20, 30 and 50 at least
50%. Observed 1990–2024 affected areas are linearly scaled to 50 years for D1
and D2b. D3 lacks a supported historical ecosystem area and is DD in the newer
runner. The public monolithic script's `50000 km²` historical placeholder must
not be used.

## A3 revision and circularity

GPM2 is an inclusive, bottom-up synthesis of more than 200 peat/organic-soil
datasets. It has two expert-judgement classes without fixed thresholds. It is
not dated to 1750 and is not a forest map. Its producer also explicitly reports
overestimation in Indonesia and Malaysia. It is therefore used only as an
**A3 historical potential-extent proxy** in two transparent scenarios:

1. peat dominated;
2. peat dominated plus peat in soil mosaic.

The current MapBiomas class-76 extent is not derived directly from GPM2, so the
comparison is not mechanically circular. Shared national peat maps among the
underlying source syntheses remain possible and cannot be quantified from the
published GPM2 metadata. Current mangrove extent is not subtracted as though it
were a 1750 mask; mangrove/non-forest peat contamination remains part of the
reason formal A3 is DD.

Areas are computed with geodesic raster cell areas or geodesic vector areas,
never from raw degree-squared geometry. The scenario threshold categories are
reported as sensitivity evidence, not adopted as formal categories.

## Reproducibility and publication weaknesses found

- Public R code contained absolute Windows/OneDrive paths.
- Rendered regional HTML exposed private local paths.
- The homepage referenced absent bibliography, CSL and image files.
- Full raw data cannot be reproduced from GitHub alone and data licences were
  not documented in a manifest.
- The public script duplicated packages, mixed ecosystem names, used Sumatra
  objects in other criterion comments, and did not write canonical result files.
- Existing HTML and CSV summaries disagree on several regional categories.

The revision adds project-relative scripts, an external data-root configuration,
machine-readable A3/C results, provenance documentation, a small synthetic
ready-to-run example, and a programmatic summary builder. The builder integrates
the revised A3/C results with explicitly labelled legacy A1/A2/B/D categories;
it does not disguise those older results as a fresh rerun. Full A/B/D refactoring
and an expert-reviewed hydrological collapse model remain future work rather
than being silently simulated here.
