# Demonstration data

The default bundled profile contains a fictional 80 × 60 km landscape on a 1 km EPSG:6933 grid. Its geometry and values were generated from mathematical rules and a fixed seed; they are not copied, sampled, or traced from a real location. The fixture includes fragmentation, small disconnected patches, partial distribution decline, spatially limited hydrological degradation, biotic transition classes, and missing environmental cells.

All bundled inputs are released under CC0-1.0. Recreate them with:

```sh
Rscript workflows/validation/make_demo_data.R
```

The optional original-data profile reads a 0.15° × 0.15° demonstration crop within the Inland Papua assessment-unit envelope from `PEATLAND_RLE_DATA_ROOT`. It writes only under ignored `demo/outputs/original_data/`. That crop is not the complete ecosystem and its outputs are not formal assessment results.

The rights-screening table explains why no original input is bundled even where general provider terms appear permissive: the exact local version, transformation history, attribution, and/or regional-boundary rights are not complete for the assembled products.
