# Congo Basin peat swamp forests: v03 units, Criteria A and D

**Status: DRAFT (preliminary, not reviewed).** This is the working analysis for the Central Congo Basin peat swamp
forest assessment, revised after the Brazzaville workshop (25-26 Nov 2026). Maintainer: GitHub user pelsen-wcs.
Last substantive update: 2026-12-11.

## Layout

| Folder | Contents |
|---|---|
| `analysis/congo_basin/` | R / Python (Earth Engine) / JS scripts, run in numbered order within each criterion |
| `data/congo_basin/units_v03/` | v03 assessment units: polygons (`Congo_Peat_Units_v03.shp`), 50 m raster (`congo_peat_units_v03.tif`), areas, the Ruki drainage split |
| `outputs/congo_basin/tables/` | Final result tables (CSV) |
| `outputs/congo_basin/figures/` | Final figures and maps (PNG) |

## Assessment units (v03)

Three units of Crezee et al. (2022) peat swamp forest (most-likely classes 4 + 5; 16.78 Mha), EPSG:4326, Crezee grid (~50 m):

| Code | Unit | Rule |
|---|---|---|
| 1 | Predominantly Rain Fed (West) | right / north bank of the Congo main stem, incl. the Ubangi-Congo interfluve |
| 2 | Predominantly Rain Fed (East) | left-bank peat draining to the Congo downstream of the Ruki confluence (Lake Tumba, Kasai incl. Lake Mai-Ndombe) |
| 3 | Predominantly River Fed (East) | left-bank peat draining to the Congo at or upstream of the Ruki confluence |

The East split follows drainage only (HydroBASINS v1c level 8, Lehner & Grill 2013). Areas: `congo_peat_units_v03_areas.csv`.
Map: `outputs/congo_basin/figures/congo_peat_units_v03_map_labelled.png`.

## Method summary

* **Potential peat forest extent** (loss and degradation up to 2025): Crezee peat + 2 km buffer, minus terra firme
  (FABDEM > 3.3 m above the local peat surface), open water and natural non-forest (savanna / herbaceous wetland never mapped
  as forest by JRC TMF 1990-2025 and with no sign of former forest in 1972-80 Landsat MSS; `critA_19b`, `critA_20`).
  245,226 km2. After 2025, loss and degradation are projected and counted inside Crezee peat only.
* **Criterion A**: JRC TMF v1_2025 forest (main), Hansen GFC v1.13 >= 30% (sensitivity), Chen et al. (2022) SSP-RCP land use.
  Three projection forms fitted to annual loss 2001-2025, the 2024 drought-fire pulse replaced by the mean of 2023 and 2025:
  lower = mean annual loss; central = rise to a plateau (logistic; best in hindcast, `critA_18`, `critA_21`); upper =
  accelerating (stress test). A1 back-projected from 2000; 1975 forest capped at the potential extent. Final: `critA_28`.
* **Criterion D**: share of remaining forest degraded (TMF class 2, cumulative), repeated degradation ~32% (TMF transition
  subtypes). Same three forms; back-projected from 2000 without a floor (degradation before ~2000 is under-detected).
  Severity scenarios upper / graded (main) / lower. Final: `critD_15`. D3: FLII (`critD_13`).

Final tables: `critA_v03_A_all_final_summary.csv`, `critD_v03_final_results.csv`.

## Running

Large inputs (rasters exported from Earth Engine, FABDEM, TMF, Hansen, Chen et al. 2022) are **not** in the repository.
Set three environment variables:

* `CONGO_RLE_DIR`: local working folder with `Data/` and `Figures/` (default `.`)
* `CONGO_RLE_GEE_DIR`: folder with the Earth Engine Drive exports (`congo_peatbuf_*`)
* `CHEN_LULC_DIR`: Chen et al. (2022) 1 km SSP-RCP land-use projections

The Earth Engine scripts (`*_fetch.py`, `gee_*.py`) use the Earth Engine Python API; `gee_viewer_A_D_loss_by_extent.js`
runs in the Code Editor.

## Data sources

Crezee et al. 2022 (Nature Geoscience) peat map; JRC TMF v1_2025 (Vancutsem et al. 2021); Hansen et al. Global Forest
Change v1.13; FABDEM (Hawker et al. 2022); HydroSHEDS / HydroBASINS and HydroRIVERS; JRC Global Surface Water; GLC_FCS30D;
Landsat MSS (USGS); MODIS MCD64A1 and FIRMS (2024 fire check); Chen et al. 2022 (Scientific Data) SSP-RCP land use;
FLII (Grantham et al. 2020). Check each source's licence before reuse.

## Not included

Earlier unit versions (v01, v02) and their scripts, which used unpublished data shared by Selena Georgiou; the Indonesia-method
D sensitivity analysis (dropped); superseded intermediate scripts and tables.
