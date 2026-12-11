## Criterion A (v03 units), A2a/A2b scenario check: forest in the potential peat extent under 8 SSP-RCP land-use scenarios,
## Chen et al. 2022 Sci Data (doi 10.1038/s41597-022-01208-6), 1 km, 2015-2100 every 5 yr, 7-class LULC (2 = forest).
## Main potential extent (Crezee peat + 2 km buffer, terra firme > 3.3 m removed), aggregated to ~250 m as the fraction of
## each cell in each unit's extent; Chen layers are cropped and resampled (nearest) to that grid.
suppressPackageStartupMessages(library(terra)); terraOptions(progress=0, memfrac=0.7)
rle <- Sys.getenv("CONGO_RLE_DIR", ".")
ch  <- Sys.getenv("CHEN_LULC_DIR", "Chen_land_projections")
od  <- file.path(rle, "Data/critA/v03")
zr  <- rast(file.path(od, "zone_unit_heightband_v03.tif"))
cut <- 3.3; b <- zr %% 1000; u <- zr %/% 1000
kp  <- b == 0 | b == 102 | (b <= 100 & (b - 1) / 10 <= cut + 1e-9)
peat0 <- b == 0
fr  <- aggregate(c(ifel(kp & u == 1, 1, 0), ifel(kp & u == 2, 1, 0), ifel(kp & u == 3, 1, 0),
                   ifel(peat0 & u == 1, 1, 0), ifel(peat0 & u == 2, 1, 0), ifel(peat0 & u == 3, 1, 0)), 5, "mean", na.rm=TRUE)
fr  <- subst(fr, NA, 0)
area <- fr * cellSize(fr[[1]], unit="km")
names(area) <- c(paste0("ext_u", 1:3), paste0("peat_u", 1:3))
cat("extent km2:", round(global(area, "sum")$sum), "\n")

files <- c(file.path(ch, "global_LULC_2015.tif"), list.files(ch, "^global_SSP.*_\\d{4}\\.tif$", recursive=TRUE, full.names=TRUE))
win <- project(as.polygons(ext(area), crs=crs(area)), crs(rast(files[1])))
out <- do.call(rbind, lapply(files, function(f) {
  r <- crop(rast(f), ext(win) + 5000, snap="out")
  fo <- project(r == 2, area, method="near")
  s  <- global(area * fo, "sum", na.rm=TRUE)$sum
  sc <- if (grepl("LULC_2015", f)) "baseline" else sub("^global_(SSP\\d_RCP\\d+)_\\d{4}\\.tif$", "\\1", basename(f))
  data.frame(scenario=sc, year=as.integer(sub(".*_(\\d{4})\\.tif$", "\\1", basename(f))),
             what=rep(c("extent", "peat"), each=3), unit=rep(1:3, 2), forest_km2=s, total_km2=global(area, "sum")$sum)
}))
write.csv(out, file.path(od, "chen_ssp_forest_by_unit_v03.csv"), row.names=FALSE)
print(aggregate(forest_km2 ~ scenario + year, out[out$what == "extent" & out$year %in% c(2015, 2025, 2050, 2075, 2100), ], sum))
cat("done\n")
