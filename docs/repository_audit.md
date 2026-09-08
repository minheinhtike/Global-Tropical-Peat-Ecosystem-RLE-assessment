# Repository and workflow audit

Audit date: 2026-09-08. The OneDrive source was inspected read-only. The GitHub clone was clean before this restructuring branch was created.

## Executive summary

The public clone began as a root-served GitHub Pages site and now also contains one existing, committed A3/C revision. The original workspace contains 1,081 files and the complete but inconsistent working material: 135 GeoTIFFs, about 60 shapefile sets, regional Rmd analyses, reports, literature, intermediate vectors, and multiple rendered sites. It also contains a 2.5 GB uncommitted `.git` directory and several zero-byte OneDrive placeholders.

The GitHub clone should be canonical for reviewed code, metadata, documentation, synthetic tests, and approved derived outputs. The original workspace should remain the preserved archive and external data root. Large, restricted, third-party, or unknown-licence inputs must remain outside Git.

Major reproducibility problems are absolute Windows paths in every legacy regional Rmd, copied criterion implementations, absent `renv.lock`, undocumented manual acquisition, incomplete WTD provenance/units, unsupported A3/C/D3 reference or collapse states, and conflicting categories between the homepage, regional HTML, curated runner, and stored CSVs. Major governance risks are unknown rights for regional boundaries, MapBiomas derivatives, JRC exports, WTD exports, PDFs, reports, workshop materials, and IUCN/partner content. The main website risk is a root-published, self-contained HTML site with no locally recorded Pages setting or automated link/build check; several 1–13 MB HTML files may be the only public copies of their exact rendered versions.

## Initial inventories

| Source | Evidence | Interpretation |
|---|---|---|
| Public clone | 49 tracked files before restructuring; clean `codex/criterion-a3-c-revision`; `origin/main` at `056c787`; no Actions workflow | Existing feature work must remain separate from this restructuring; Pages appears root-served |
| Original workspace | 1,081 files; 4.8 GB top-level Indonesia allocation plus large spatial placeholders; 135 tif, 80 pdf, 60 shp, 13 Rmd, 2 R | Analysis archive, not publication-ready repository |
| Original curated subproject | Portable `run_assessments.R`, five parameterized profiles, summary Rmd and generated HTML; local Git commit without remote | Competing workflow; scientifically unvalidated and not automatically authoritative |

Representative spatial metadata: GPM2 is WGS84, 0.009981 degrees, 15,295 × 36,017; MapBiomas 2024 is WGS84, 0.0002695 degrees, 63,429 × 170,756; WTD 1990 is WGS84, 0.008983 degrees; ERA5-Land L4 2025 is WGS84, 0.098815 degrees; JRC transition is WGS84, 0.0002695 degrees. The Sumatra boundary has five polygon features in WGS84 and fields `COUNT`, `SHAPE_Leng`, `SHAPE_Area`, and `PtLnd_lvl4`.

## File classification

| Current path | Source | Role/status | Proposed destination | Publication class | Action and reason |
|---|---|---|---|---|---|
| `index.Rmd`, `index.html`, `assessments/`, `images/` | clone | Current Pages site | retain paths | review required | Preserve URLs and root Pages behavior |
| `R/criterion_A3.R`, `R/criterion_C.R`, `R/build_summary.R`, `R/utils.R` | clone feature branch | Current but partial | `R/` | public after review | Keep reusable functions; remove implicit execution |
| former `R/run_*.R` | clone feature branch | Entry points | `analysis/` | public after review | Separate execution from functions |
| `R_script/*_v01.Rmd` | original | Legacy, duplicated, path-bound | no migration yet | review required | Contains absolute local paths and unresolved methods |
| `Global Peatland RLE Assessment - Indonesia Case/` | original | Competing curated workflow | candidate under `archive/` or selective refactor | review required | Results conflict with current branch; needs scientific decision |
| `Indonesia/MapBiomas_donwload/` | original | Raw/external public candidate, very large | external data root | licence review | Scripted acquisition after provider/version confirmation |
| `Indonesia/Regional_Shp/` | original | Input boundaries | external data root | unknown | Ownership and authority are undocumented |
| `Indonesia/peatland_shp/`, `Indonesia/shp/`, `R_outputs_shp/` | original | Derived/intermediate vectors | external data root | source terms apply | Hundreds of MB and heavily duplicated |
| `Indonesia/WTD1990_2015/` | original | Criterion C input | external data root | unknown | Provider, units, sign, version, licence missing |
| `Indonesia/ERA5_lvl4_SM/` | original | Criterion C input | scripted external download | licence review | Only deep layer annual means present |
| `Indonesia/ForestTrans/` | original | Criterion D input | scripted external download | licence review | Version, class mapping, preprocessing not recorded |
| `GPM2022_GMC*` | original | A3 proxy | external/manual acquisition | public but no Git redistribution | Large/source-licensed; checksum and citation suffice |
| `Literature Tropical Peatlands/`, `Indonesia/References_Indo_Peatland/` | original | Literature PDFs | exclude; keep bibliographic metadata only | third-party | Do not republish PDFs |
| `Report/`, workshop files, one-pagers | original | Reports and partner materials | exclude pending owner review | restricted/unknown | Possible confidential, branded, or unpublished material |
| `.RData`, `.Rhistory`, `.Rproj.user`, caches/logs | original | Session/generated clutter | exclude | private/local | Non-reproducible and potentially sensitive |

## Duplicate and version conflicts

| Candidates | Evidence | Recommendation | Confidence | Decision required |
|---|---|---|---|---|
| `Indonesia/peatland_shp/2024_co1.*` and `Indonesia/shp/peat_landRasterT_2024_co1.*` | principal `.shp` components have matching 262,019,288-byte sizes; analogous 2019–2023 sets repeat | Treat `peatland_shp/2024_co1.*` as the current input path but retain archive copies until checksums and provenance are reviewed | medium | yes |
| `R_outputs_shp/peat_landRasterT_*_lvl4.*` and annual `Indonesia/shp/` vectors | Same year-based derivation pattern; hundreds of MB each | Generated intermediates; regenerate rather than publish | medium | yes |
| `R_script/*_v01.Rmd`, monolithic public script, and curated `run_assessments.R` | Overlapping A–D logic but different thresholds, paths, outputs, and completeness | Do not choose by filename/date; refactor criterion-by-criterion with regression tests | high | yes |
| Public regional HTML and original `R_script/*_v01.html` | Same names but bytewise different | Retain currently published HTML until source/results are reconciled | high | yes |
| `PeatLand_Indon_V01.Rmd`, `PeatLand_Indon_V02.html`, homepage | Version suffix and content overlap | Homepage remains current public entry; classify V01/V02 as legacy evidence | high | no |
| Two ERA5-L4 directory/download copies and ZIP | Same 2020–2025 naming | Retain one external canonical acquisition after checksums; do not commit | medium | yes |
| Workshop ToR `v01` and `v02` | Explicit competing versions | `v02` is likely later but owner must confirm; keep both in archive | low | yes |

## Reproducibility gaps and scientific risks

- No complete canonical A1/A2/B/D scripts or fresh end-to-end results exist in the clone.
- MapBiomas download/version/class metadata, regional-boundary provenance, JRC preprocessing, and WTD source metadata are missing.
- WTD omits 2004, 2006, and 2008; its values may be metres while legacy text/code implied centimetres.
- ERA5-Land layers 2/3, monthly data, and dry-season diagnostics are unavailable.
- GPM2 is not an observed 1750 forest map; formal A3 therefore remains DD.
- No supported historical baseline exists for D3; no validated Criterion C collapse model exists.
- B numeric screens do not establish the additional continuing-decline/threat/location condition.
- EPSG:6933 is appropriate for 10 km AOO and planar area, but legacy workflows mix `sf`, `terra`, rasterization, and resampling without complete regression checks.
- Five large regional Rmd files repeat logic and embed absolute `C:/...` paths. Several public HTML files previously exposed those paths.
- The integrated summary intentionally mixes revised A3/C with legacy A1/A2/B/D, so it is traceable but not a fresh assessment.
- `renv` is not installed and no lockfile exists. A lockfile generated before choosing the authoritative workflow would freeze the wrong dependency set.

## Data-publication assessment

1. Safe and small enough: synthetic `data/example/` and non-sensitive metadata/configuration.
2. Public but too large: potentially GPM2, MapBiomas, ERA5-Land, JRC TMF, and mangrove data, subject to confirmed terms.
3. Public requiring scripted download: MapBiomas, ERA5-Land, and JRC are candidates after version/API/licence confirmation.
4. Restricted/access-controlled: none can be conclusively classified from local evidence; workshop/report materials should be treated as restricted pending review.
5. Unknown licence/ownership: regional boundaries, WTD, derived MapBiomas vectors, most local reports and source exports.
6. Generated intermediates: annual shapefile derivatives, caches, zonal products, and most `R_outputs_shp/` content.
7. Final derived outputs: current CSV/PNG/HTML products may be publishable only after source-licence and scientific review.

## Migration decision

This branch migrates no original spatial data, PDFs, reports, workshop documents, or legacy Rmd files. It adds structure, governance, validation, and entry-point separation around the existing committed workflow. This is reversible and avoids changing methods or public URLs. The exact source archive remains unchanged.
