# Demonstration-to-canonical-function crosswalk

| Demonstration stage | Existing or canonical function | Reusable as-is | Refactor made | Scientific concern |
|---|---|---:|---|---|
| Repository/data validation | `project_root()`, `assert_required_files()`, `assert_unique_ids()` | yes | Extended validation in demo runner | Exact source metadata remain incomplete for original data |
| Area | legacy `terra::cellSize()` patterns | no | Added `calculate_area_km2()` and reused it in demo spatial metrics | Do not infer area from geographic degree-squared geometry |
| Decline | inline A3 formula | no | Added `calculate_percentage_decline()` and adopted it in maintained A3 | A1 window and A2 projection still require formal treatment |
| A thresholds | `assign_category_a1_a2()`, legacy `assign_category_A3()` | partly | Canonicalized A3 as `assign_category_a3()` | Threshold crossing does not validate an input baseline |
| EOO | legacy `redlistr`/convex-hull variants | no | Added `calculate_eoo()` | Outliers and mapped uncertainty require review in real assessments |
| AOO | legacy grid implementations | no | Added `calculate_aoo()` with projected 10 km cells | Additional Criterion B conditions are separate |
| Criterion C severity | several copied equations | no | Added `calculate_relative_severity()` and `calculate_extent_affected()` | Reference/collapse states are simulated in bundle and unresolved in original data |
| Criterion C/D thresholds | copied threshold matrices | no | Added canonical `assign_category_c()`/`assign_category_d()` | Demonstration values are illustrative, not validated collapse models |
| Final synthesis | `rle_category_rank()` and legacy builder | partly | Added status-filtered `synthesise_categories()` | Illustrative results must never be merged into formal outputs |
| Result schema | inconsistent tables | no | Added `new_result_row()` | Status fields are mandatory for interpretation |

Legacy regional Rmd code remains isolated because it duplicates methods, embeds local paths, and contains unresolved thresholds. The demonstration does not source it.
