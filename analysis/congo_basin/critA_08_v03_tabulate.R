## Criterion A on the v03 units (workshop revision): unit allocation of the 2 km buffer ring + tabulation of annual forest
## area by unit and height-above-peat-surface band, for each forest product found in the GEE Drive folder:
##   tmf      = JRC TMF v1_2025 undisturbed + degraded (classes 1-2), Dec 1990-2025          (critA_03 export)
##   hansen30 = Hansen GFC v1.13, treecover2000 >= 30% minus loss, 2000-2025                  (critA_07 export)
## zone = unit * 1000 + band, as in critA_03 (band 0 = Crezee peat; 1..101 height bands; 102 = no height value).
## v03 units: 1 = Predominantly Rain Fed (West), 2 = Predominantly Rain Fed (East), 3 = Predominantly River Fed (East).
suppressPackageStartupMessages(library(terra)); terraOptions(progress=0, memfrac=0.7)
rle <- Sys.getenv("CONGO_RLE_DIR", ".")
gd  <- Sys.getenv("CONGO_RLE_GEE_DIR", Sys.glob(path.expand("~/Library/CloudStorage/GoogleDrive-*/My Drive/congo_peat_RLE_A"))[1])
od  <- file.path(rle, "Data/critA/v03"); dir.create(od, showWarnings=FALSE, recursive=TRUE)
peat <- rast(file.path(rle, "Data/peat_units_prototype/tmp_peat.tif"))
rh   <- rast(file.path(rle, "Data/critA/height_above_peat_surface_m.tif"))

af <- file.path(od, "unit_alloc_3km_v03.tif")
if (!file.exists(af)) {
  u <- rast(file.path(rle, "Data/peat_units_v03/congo_peat_units_v03.tif"))
  if (!compareGeom(u, peat, stopOnError=FALSE)) u <- resample(u, peat, method="near")
  a <- aggregate(u, 5, "modal", na.rm=TRUE)                                      # ~250 m
  for (i in 1:12) a <- focal(a, w=3, fun="modal", na.policy="only", na.rm=TRUE)   # grow ~3 km
  cover(u, resample(a, u, method="near"), filename=af, overwrite=TRUE, datatype="INT1U")
}
al <- rast(af); print(freq(al))
band <- ifel(!is.na(peat), 0, ifel(is.na(rh), 102, clamp(ceiling(rh * 10), 0, 100) + 1))
zone <- mask(al * 1000 + band, rh, filename=file.path(od, "zone_unit_heightband_v03.tif"), overwrite=TRUE, datatype="INT2U")
csz  <- cellSize(peat, unit="km", transform=TRUE)

prods <- list(tmf=list(pat="^congo_peatbuf_tmf_forestpct.*\\.tif$", yrs=1990:2025),
              hansen30=list(pat="^congo_peatbuf_hansen30_forestpct.*\\.tif$", yrs=2000:2025))
for (p in names(prods)) {
  if (file.exists(file.path(od, sprintf("%s_forest_by_unit_heightband_v03.rds", p)))) { cat(p, ": already tabulated\n"); next }
  fl <- list.files(gd, prods[[p]]$pat, full.names=TRUE)
  if (!length(fl)) { cat(p, ": no export files yet, skipped\n"); next }
  fr <- crop(vrt(fl), peat, snap="near")
  stopifnot(compareGeom(fr, peat), nlyr(fr) == length(prods[[p]]$yrs)); names(fr) <- paste0("f", prods[[p]]$yrs)
  w <- c(csz, fr * csz / 100); names(w) <- c("area_km2", names(fr))
  z <- zonal(w, zone, "sum", na.rm=TRUE); names(z)[1] <- "zone"
  z$unit <- z$zone %/% 1000; z$band <- z$zone %% 1000
  saveRDS(z, file.path(od, sprintf("%s_forest_by_unit_heightband_v03.rds", p)))
  cat(p, "\n"); print(aggregate(as.formula(sprintf("cbind(area_km2, f%d, f2025) ~ unit", prods[[p]]$yrs[1])), z, sum))
}
cat("done\n")
