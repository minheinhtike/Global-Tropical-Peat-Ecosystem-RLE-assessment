## Where did the 2024 TMF forest-loss spike happen? Annual loss per 50 m cell from the TMF forest-% series, inside the main
## potential extent; 2024 loss vs the 2019-2023 mean; hotspots on ~5 km cells; patch sizes; distance to large rivers.
suppressPackageStartupMessages({library(terra); library(sf)}); terraOptions(progress=0, memfrac=0.7); sf_use_s2(FALSE)
rle <- Sys.getenv("CONGO_RLE_DIR", ".")
gd  <- Sys.getenv("CONGO_RLE_GEE_DIR", Sys.glob(path.expand("~/Library/CloudStorage/GoogleDrive-*/My Drive/congo_peat_RLE_A"))[1])
od  <- file.path(rle, "Data/critA/v03"); sd <- file.path(od, "spike2024"); dir.create(sd, showWarnings=FALSE)
peat <- rast(file.path(rle, "Data/peat_units_prototype/tmp_peat.tif"))
zr  <- rast(file.path(od, "zone_unit_heightband_v03.tif")); b <- zr %% 1000; u <- zr %/% 1000
kp  <- b == 0 | b == 102 | (b <= 100 & (b - 1) / 10 <= 3.3 + 1e-9)
fr  <- crop(vrt(list.files(gd, "^congo_peatbuf_tmf_forestpct.*\\.tif$", full.names=TRUE)), peat, snap="near"); names(fr) <- paste0("f", 1990:2025)
csz <- cellSize(peat, unit="km", transform=TRUE)
yl  <- 2018:2025
L   <- rast(lapply(2:length(yl), function(i) max(fr[[paste0("f", yl[i - 1])]] - fr[[paste0("f", yl[i])]], 0) * csz / 100)); names(L) <- paste0("L", yl[-1])
L   <- mask(L, kp, maskvalues=c(0, NA))
L   <- writeRaster(L, file.path(sd, "tmf_loss_km2_2019_2025.tif"), overwrite=TRUE)
inpeat <- !is.na(peat)
## totals by unit x peat/fringe
zz <- u * 10 + inpeat
z  <- zonal(L, zz, "sum", na.rm=TRUE); names(z)[1] <- "z"; z$unit <- z$z %/% 10; z$peat <- z$z %% 10
z$base_mean_2019_23 <- rowMeans(z[paste0("L", 2019:2023)]); z$ratio_2024 <- z$L2024 / z$base_mean_2019_23
print(z[, c("unit", "peat", "L2023", "L2024", "L2025", "base_mean_2019_23", "ratio_2024")])
write.csv(z, file.path(sd, "loss_by_unit_peat_2019_2025.csv"), row.names=FALSE)
## ~5 km grid
F5 <- 100
a24 <- aggregate(L$L2024, F5, "sum", na.rm=TRUE); ab <- aggregate(mean(L[[paste0("L", 2019:2023)]]), F5, "sum", na.rm=TRUE)
ap  <- aggregate(L$L2024 * inpeat, F5, "sum", na.rm=TRUE)
g <- as.data.frame(c(a24, ab, ap), xy=TRUE, na.rm=FALSE); names(g)[3:5] <- c("l24", "base", "l24_peat"); g <- g[!is.na(g$l24) & g$l24 > 0, ]
g <- g[order(-g$l24), ]; g$cum_share <- cumsum(g$l24) / sum(g$l24)
cat("\n5-km cells with 2024 loss:", nrow(g), " cells holding 50% of 2024 loss:", which(g$cum_share >= .5)[1], " 80%:", which(g$cum_share >= .8)[1], "\n")
print(head(g, 25), row.names=FALSE)
writeRaster(c(a24, ab, ap), file.path(sd, "loss2024_base_peat_5km.tif"), overwrite=TRUE)
write.csv(g, file.path(sd, "loss2024_5km_cells.csv"), row.names=FALSE)
## patches of 2024 loss (50 m cells with >= 50% forest lost in 2024)
m24 <- L$L2024 / csz * 100 >= 50; m23 <- mean(L[[paste0("L", 2019:2023)]]) / csz * 100 >= 10   # rough comparison
pt <- patches(classify(m24, cbind(0, NA)), directions=8)
ps <- freq(pt); ps$km2 <- ps$count * 0.0024
cat("\n2024 loss patches:", nrow(ps), " median km2:", median(ps$km2), " share of area in patches > 1 km2:", round(sum(ps$km2[ps$km2 > 1]) / sum(ps$km2), 3),
    " > 10 km2:", round(sum(ps$km2[ps$km2 > 10]) / sum(ps$km2), 3), " largest:", round(max(ps$km2), 1), "\n")
## patches for a normal year (2022), same rule
m22 <- L$L2022 / csz * 100 >= 50; p22 <- freq(patches(classify(m22, cbind(0, NA)), directions=8)); p22$km2 <- p22$count * 0.0024
cat("2022 loss patches:", nrow(p22), " median km2:", median(p22$km2), " share > 1 km2:", round(sum(p22$km2[p22$km2 > 1]) / sum(p22$km2), 3), " largest:", round(max(p22$km2), 1), "\n")
big <- ps[order(-ps$km2), ][1:15, ]
cen <- do.call(rbind, lapply(big$value, function(v) { e <- ext(trim(pt == v | NA, value=NA)); data.frame(id=v, x=mean(e[1:2]), y=mean(e[3:4])) }))
print(cbind(big[, c("value", "km2")], cen[, 2:3]), row.names=FALSE)
