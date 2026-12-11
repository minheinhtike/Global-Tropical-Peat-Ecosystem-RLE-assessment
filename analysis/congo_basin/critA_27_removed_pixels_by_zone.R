## Forest (TMF, Hansen) and TMF cumulative degradation inside the pixels removed by the moderate revised potential extent
## (natural non-forest v2 categories 1-3), by zone (unit*1000 + height band), so every series can be rebuilt on the revised extent
## by subtracting these from the critA_08 / critD_07 zone tables.
suppressPackageStartupMessages(library(terra)); terraOptions(progress=0, memfrac=0.7)
rle <- Sys.getenv("CONGO_RLE_DIR", ".")
gd  <- Sys.getenv("CONGO_RLE_GEE_DIR", Sys.glob(path.expand("~/Library/CloudStorage/GoogleDrive-*/My Drive/congo_peat_RLE_A"))[1])
od  <- file.path(rle, "Data/critA/v03")
peat <- rast(file.path(rle, "Data/peat_units_prototype/tmp_peat.tif"))
zone <- rast(file.path(od, "zone_unit_heightband_v03.tif"))
nnf <- crop(vrt(list.files(gd, "^congo_peatbuf_natural_nonforest_cat_v2.*\\.tif$", full.names=TRUE)), peat, snap="near")
zrm <- mask(zone, nnf %in% 1:3, maskvalues=0)
csz <- cellSize(peat, unit="km", transform=TRUE)
run <- function(pat, nm) { r <- crop(vrt(list.files(gd, pat, full.names=TRUE)), peat, snap="near"); names(r) <- nm
  w <- c(csz, r * csz / 100); names(w) <- c("area_km2", nm); z <- zonal(w, zrm, "sum", na.rm=TRUE); names(z)[1] <- "zone"; z }
out <- list(
  tmf = run("^congo_peatbuf_tmf_forestpct.*\\.tif$", paste0("f", 1990:2025)),
  hansen30 = run("^congo_peatbuf_hansen30_forestpct.*\\.tif$", paste0("f", 2000:2025)),
  deg = run("^congo_peatbuf_tmf_degradation_cum.*\\.tif$", as.vector(rbind(paste0("d1_", 1990:2025), paste0("d2_", 1990:2025)))))
saveRDS(out, file.path(od, "removed_nnf_by_zone_v03.rds"))
for (n in names(out)) { z <- out[[n]]; cat(n, "\n"); print(colSums(z[, c(2, 3, ncol(z))])) }
cat("done\n")
