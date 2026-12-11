## Criterion A, step 3: annual TMF forest area (undisturbed + degraded, classes 1-2; JRC TMF v1_2025) 1990-2025,
## tabulated by draft unit and by height-above-peat-surface band, so any terra firme cut-off can be applied afterwards.
## zone = unit * 1000 + band; band 0 = Crezee peat (always kept); bands 1..101 = buffer-ring pixels with height
## <= 0, (0,0.1], ..., (9.9,10], > 10 m (band b covers height <= (b-1)/10 m); 102 = no height value.
suppressPackageStartupMessages(library(terra)); terraOptions(progress=0, memfrac=0.7)
rle <- Sys.getenv("CONGO_RLE_DIR", ".")
gd  <- Sys.getenv("CONGO_RLE_GEE_DIR", "congo_peat_RLE_A")
od  <- file.path(rle, "Data/critA")
peat <- rast(file.path(rle, "Data/peat_units_prototype/tmp_peat.tif"))
al   <- rast(file.path(od, "unit_alloc_3km.tif"))
rh   <- rast(file.path(od, "height_above_peat_surface_m.tif"))
fr   <- crop(vrt(list.files(gd, "^congo_peatbuf_tmf_forestpct.*\\.tif$", full.names=TRUE)), peat, snap="near")
stopifnot(compareGeom(fr, peat), nlyr(fr) == 36); names(fr) <- paste0("f", 1990:2025)

band <- ifel(!is.na(peat), 0, ifel(is.na(rh), 102, clamp(ceiling(rh * 10), 0, 100) + 1))   # 102 = no height value
zone <- mask(al * 1000 + band, rh,    # rh is NA outside the 2 km buffer (TMF export has 0 there, not NA)
             filename=file.path(od, "zone_unit_heightband.tif"), overwrite=TRUE, datatype="INT2U")
csz  <- cellSize(peat, unit="km", transform=TRUE)
w    <- c(csz, fr * csz / 100); names(w) <- c("area_km2", names(fr))
z    <- zonal(w, zone, "sum", na.rm=TRUE); names(z)[1] <- "zone"
z$unit <- z$zone %/% 1000; z$band <- z$zone %% 1000
saveRDS(z, file.path(od, "tmf_forest_by_unit_heightband.rds"))
write.csv(z, file.path(od, "tmf_forest_by_unit_heightband.csv"), row.names=FALSE)
print(aggregate(cbind(area_km2, f1990, f2025) ~ unit + I(band == 0), z, sum))
cat("done\n")
