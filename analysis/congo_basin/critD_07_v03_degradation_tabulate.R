## Criterion D (v03 units): tabulate the annual cumulative-degradation series (critD_06 export) by unit and height band,
## on the same zones as Criterion A (critA_08), so the same potential-extent variants can be applied.
suppressPackageStartupMessages(library(terra)); terraOptions(progress=0, memfrac=0.7)
rle <- Sys.getenv("CONGO_RLE_DIR", ".")
gd  <- Sys.getenv("CONGO_RLE_GEE_DIR", Sys.glob(path.expand("~/Library/CloudStorage/GoogleDrive-*/My Drive/congo_peat_RLE_A"))[1])
od  <- file.path(rle, "Data/critD/v03"); dir.create(od, showWarnings=FALSE, recursive=TRUE)
peat <- rast(file.path(rle, "Data/peat_units_prototype/tmp_peat.tif"))
zone <- rast(file.path(rle, "Data/critA/v03/zone_unit_heightband_v03.tif"))
yrs <- 1990:2025
dg  <- crop(vrt(list.files(gd, "^congo_peatbuf_tmf_degradation_cum.*\\.tif$", full.names=TRUE)), peat, snap="near")
stopifnot(compareGeom(dg, peat), nlyr(dg) == 2 * length(yrs))
names(dg) <- as.vector(rbind(paste0("d1_", yrs), paste0("d2_", yrs)))
csz <- cellSize(peat, unit="km", transform=TRUE)
z <- zonal(dg * csz / 100, zone, "sum", na.rm=TRUE); names(z)[1] <- "zone"
z$unit <- z$zone %/% 1000; z$band <- z$zone %% 1000
saveRDS(z, file.path(od, "tmf_degradation_by_unit_heightband_v03.rds"))
print(aggregate(cbind(d1_1990, d1_2025, d2_2025) ~ unit, z, sum))
cat("done\n")
