## Tabulate the natural non-forest categories (critA_19) by v03 unit inside the main potential extent, build the revised
## extents (conservative = mask categories 1-2; moderate = 1-3), and check whether the revised extent caps the A1 back-projection
## of 1975 forest (the only place the extent enters the A numbers: masked pixels are never TMF forest, so the 1990-2025 series,
## A2 and D are unchanged).
suppressPackageStartupMessages(library(terra)); terraOptions(progress=0, memfrac=0.7)
rle <- Sys.getenv("CONGO_RLE_DIR", ".")
gd  <- Sys.getenv("CONGO_RLE_GEE_DIR", Sys.glob(path.expand("~/Library/CloudStorage/GoogleDrive-*/My Drive/congo_peat_RLE_A"))[1])
od  <- file.path(rle, "Data/critA/v03")
peat <- rast(file.path(rle, "Data/peat_units_prototype/tmp_peat.tif"))
zr  <- rast(file.path(od, "zone_unit_heightband_v03.tif")); b <- zr %% 1000; u <- zr %/% 1000
kp  <- b == 0 | b == 102 | (b <= 100 & (b - 1) / 10 <= 3.3 + 1e-9)
ct  <- crop(vrt(list.files(gd, "^congo_peatbuf_natural_nonforest_cat_v2.*\\.tif$", full.names=TRUE)), peat, snap="near")
stopifnot(compareGeom(ct, peat))
csz <- cellSize(peat, unit="km", transform=TRUE)
inpeat <- !is.na(peat)
z <- mask(u * 100 + inpeat * 10 + ct, kp, maskvalues=c(0, NA))
tb <- zonal(csz, z, "sum", na.rm=TRUE); names(tb) <- c("code", "km2")
tb$unit <- tb$code %/% 100; tb$peat <- (tb$code %/% 10) %% 10; tb$cat <- tb$code %% 10
labs <- c("0 TMF forest at some point (not a candidate)", "1 open water", "2 natural non-forest, MSS-confirmed",
          "3 natural non-forest, maps only", "4 former forest / human use (kept)", "5 uncertain (kept)")
tb$category <- labs[tb$cat + 1]
write.csv(tb, file.path(od, "natural_nonforest_by_unit_v2.csv"), row.names=FALSE)
w <- xtabs(km2 ~ category + unit, tb); w <- cbind(w, all=rowSums(w)); print(round(w))
cat("\ncandidates inside Crezee peat (km2):", round(sum(tb$km2[tb$peat == 1 & tb$cat > 0])), "\n")

## revised extents and the A1 cap (TMF, linear and accelerating back-projections from critA_14)
ex <- aggregate(km2 ~ unit, tb, sum); ex <- rbind(ex, data.frame(unit=9, km2=sum(ex$km2)))
m1 <- aggregate(km2 ~ unit, tb[tb$cat %in% 1:2, ], sum); m2 <- aggregate(km2 ~ unit, tb[tb$cat %in% 1:3, ], sum)
m1 <- rbind(m1, data.frame(unit=9, km2=sum(m1$km2))); m2 <- rbind(m2, data.frame(unit=9, km2=sum(m2$km2)))
un <- c("Predominantly Rain Fed (West)", "Predominantly Rain Fed (East)", "Predominantly River Fed (East)", "All three units")
s  <- read.csv(file.path(od, "critA_v03_forest_series.csv")); s <- s[s$product == "tmf" & grepl("\\(main\\)", s$variant) & s$year == 2025, ]
r  <- read.csv(file.path(od, "critA_v03_peatproj_declines.csv")); r <- r[r$product == "tmf" & r$window == "A1", ]
res <- data.frame(unit=un, extent_now=ex$km2, extent_conservative=ex$km2 - m1$km2[match(ex$unit, m1$unit)],
                  extent_moderate=ex$km2 - m2$km2[match(ex$unit, m2$unit)], F2025=s$forest_km2[match(un, s$unit)])
for (f in c("linear", "accelerating")) {
  a1 <- r$decline[r$form == f][match(un, r$unit[r$form == f])]; F75 <- res$F2025 / (1 - a1 / 100)
  res[[paste0("F1975_", f)]] <- F75; res[[paste0("A1_", f, "_now")]] <- a1
  for (m in c("conservative", "moderate")) res[[paste0("A1_", f, "_", m)]] <- 100 * (1 - res$F2025 / pmin(F75, res[[paste0("extent_", m)]]))
}
num <- sapply(res, is.numeric); res[num] <- lapply(res[num], round, 2)
write.csv(res, file.path(od, "natural_nonforest_extent_A1_check_v2.csv"), row.names=FALSE)
options(width=200); print(res, row.names=FALSE)
