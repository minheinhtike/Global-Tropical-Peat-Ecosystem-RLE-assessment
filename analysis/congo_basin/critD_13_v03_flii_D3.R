## Criterion D3 only (workshop: keep the FLII approach, v03 units, D3 only): Forest Landscape Integrity Index (FLII v9, 300 m,
## annual 2018-2025) on Crezee et al. (2022) peat, following the Mozambique national RLE (FLII bands -> relative severity),
## with updated FLII integrity thresholds 7.6 (low/medium) and 9.8 (medium/high):
##   FLII >= 9.8 high -> RS < 50% | 7.6-9.8 medium -> RS >= 50% | 4-7.6 low -> RS >= 70% | < 4 -> RS >= 90%
##   D3 extents: E90 = % peat with FLII < 4, E70 = < 7.6, E50 = < 9.8; thresholds CR 90/90, EN 90/70 | 70/90, VU 90/50 | 70/70 | 50/90.
## Main result: 2025. Robustness: 2023-2025 median, each year 2018-2025, and alternative band cut-offs.
## The v02 D2b trend extrapolation (critD_01) is dropped. Weights: peat area of each v03 unit within each 300 m FLII cell.
suppressPackageStartupMessages({library(terra); library(sf); library(ggplot2); library(tidyterra)})
terraOptions(progress=0, memfrac=0.7); sf_use_s2(FALSE)
rle <- Sys.getenv("CONGO_RLE_DIR", ".")
od  <- file.path(rle, "Data/critD/v03"); fd <- file.path(rle, "Figures/critD")
ul  <- c("Predominantly Rain Fed (West)", "Predominantly Rain Fed (East)", "Predominantly River Fed (East)", "All three units")
short <- c("Rain Fed (West)", "Rain Fed (East)", "River Fed (East)", "All three units")
YRS <- 2018:2025
F <- rast(file.path(rle, "Data/critD", sprintf("flii_v9_%d.tif", YRS))); names(F) <- paste0("y", YRS)
F <- classify(F, cbind(65535, NA)) / 1000

## 1. weights: Crezee peat area (km2) of each v03 unit per FLII cell (as critD_01)
u   <- rast(file.path(rle, "Data/peat_units_v03/congo_peat_units_v03.tif"))
csz <- cellSize(u, unit="km", transform=TRUE)
wf  <- file.path(od, "flii_cell_weights_v03.rds")
if (!file.exists(wf)) {
  W <- rast(lapply(1:3, function(k) { a <- aggregate(csz * (u == k), 6, "sum", na.rm=TRUE)
    r <- resample(a, F[[1]], method="near"); r * (global(a, "sum", na.rm=TRUE)[1, 1] / global(r, "sum", na.rm=TRUE)[1, 1]) }))
  saveRDS(values(W, mat=TRUE), wf)
}
wm  <- readRDS(wf); wm[is.na(wm)] <- 0; keep <- which(rowSums(wm) > 0); wm <- wm[keep, , drop=FALSE]
wm  <- cbind(wm, rowSums(wm))
print(data.frame(unit=short, peat_km2=round(colSums(wm))))
fm  <- values(F, mat=TRUE)[keep, ]

## 2. band shares and D3
grade3 <- function(e90, e70, e50) if (e90 >= 90) "CR" else if (e90 >= 70 || e70 >= 90) "EN" else if (e90 >= 50 || e70 >= 70 || e50 >= 90) "VU" else "LC"
shares <- function(f, cuts=c(4, 7.6, 9.8)) do.call(rbind, lapply(1:4, function(k) {
  w <- wm[, k]; p <- w / sum(w) * 100; na <- is.na(f)
  e90 <- sum(p[!na & f < cuts[1]]); e70 <- sum(p[!na & f < cuts[2]]); e50 <- sum(p[!na & f < cuts[3]]); unk <- sum(p[na])
  data.frame(unit=short[k], high=100 - e50 - unk, medium=e50 - e70, low_4plus=e70 - e90, low_below4=e90, no_flii=unk,
             mean_flii=weighted.mean(f, w, na.rm=TRUE), E90=e90, E70=e70, E50=e50,
             D3=grade3(e90, e70, e50), D3_if_unknown_low=grade3(e90 + unk, e70 + unk, e50 + unk))
}))
yr  <- do.call(rbind, lapply(seq_along(YRS), function(j) cbind(year=YRS[j], shares(fm[, j]))))
med <- apply(fm[, YRS %in% 2023:2025], 1, median)
snap <- rbind(cbind(test="Main: 2025, cut-offs 4 / 7.6 / 9.8", shares(fm[, YRS == 2025])),
              cbind(test="Median 2023-2025", shares(med)),
              cbind(test="Lowest band at < 3", shares(fm[, YRS == 2025], c(3, 7.6, 9.8))),
              cbind(test="Lowest band at < 5", shares(fm[, YRS == 2025], c(5, 7.6, 9.8))),
              cbind(test="All cut-offs 1 lower (3 / 6.6 / 8.8)", shares(fm[, YRS == 2025], c(3, 6.6, 8.8))),
              cbind(test="Original FLII classes (4 / 6 / 9.6)", shares(fm[, YRS == 2025], c(4, 6, 9.6))))
num <- c("high", "medium", "low_4plus", "low_below4", "no_flii", "mean_flii", "E90", "E70", "E50")
yr[num] <- round(yr[num], 2); snap[num] <- round(snap[num], 2)
write.csv(yr, file.path(od, "flii_D3_by_year_v03.csv"), row.names=FALSE)
write.csv(snap, file.path(od, "flii_D3_results_v03.csv"), row.names=FALSE)
print(snap[, c("test", "unit", "high", "medium", "low_4plus", "low_below4", "mean_flii", "E90", "E70", "E50", "D3")], row.names=FALSE)
print(yr[, c("year", "unit", "E90", "E70", "E50", "mean_flii", "D3")], row.names=FALSE)

## 3. figures
bcol <- c(high="#10523d", medium="#9bcba9", low_4plus="#e3b23c", low_below4="#9c481d", no_flii="#d9d9d9")
blab <- c(high="High (>= 9.8): RS < 50%", medium="Medium (7.6-9.8): RS >= 50%", low_4plus="Low (4-7.6): RS >= 70%", low_below4="Very low (< 4): RS >= 90%", no_flii="No FLII value")
## (a) band shares by year (robustness of the D3 snapshot)
for (ext in c("png", "pdf")) {
  fp <- file.path(fd, paste0("D3_flii_bands_by_year_v03.", ext))
  if (ext == "png") png(fp, width=11, height=7.5, units="in", res=180) else pdf(fp, width=11, height=7.5)
  tryCatch({
    par(mfrow=c(2, 2), mar=c(3.5, 4.6, 2.5, 1), oma=c(4, 0, 2, 0))
    for (k in seq_along(short)) {
      d <- yr[yr$unit == short[k], ]; m <- t(as.matrix(d[, names(bcol)])); colnames(m) <- d$year
      barplot(m, col=bcol, border=NA, ylab="Share of peat area (%)", main=sprintf("%s | D3 2025: %s", short[k], d$D3[d$year == 2025]), las=1, cex.names=.85)
    }
    mtext("Criterion D3: FLII integrity bands on Crezee peat by year, v03 units (FLII v9, 300 m)", 3, outer=TRUE, font=2, line=0.3)
    par(fig=c(0, 1, 0, 1), oma=c(0, 0, 0, 0), mar=c(0, 0, 0, 0), new=TRUE); plot.new()
    legend("bottom", blab, fill=bcol, border=NA, ncol=3, bty="n", cex=.85, inset=c(0, .005))
  }, finally=dev.off())
}
## (b) map: FLII band in 2025 on peat cells, with the v03 unit divides (as the A and D maps)
b25 <- fm[, YRS == 2025]; cls <- ifelse(is.na(b25), 5, ifelse(b25 >= 9.8, 1, ifelse(b25 >= 7.6, 2, ifelse(b25 >= 4, 3, 4))))
br  <- setValues(F[[1]], NA_real_); br[keep] <- cls; br <- as.factor(crop(br, ext(15, 23.4, -4.52, 3.306)))
co  <- rnaturalearth::ne_countries(scale="medium", returnclass="sf"); co <- co[co$iso_a3 %in% c("COD","COG","CAF","GAB","CMR"), ]
hr  <- st_read(file.path(rle, "Data/peat_units_prototype/hydrorivers_segmented.gpkg"), quiet=TRUE)
riv <- hr[hr$UPLAND_SKM >= 20000, ]; cg <- st_line_merge(st_union(hr[hr$river_id == 11117057, ]))
grp <- st_read(file.path(rle, "Data/peat_units_v03/east_split_ruki_confluence_hybas08.gpkg"), quiet=TRUE)
west <- st_read(file.path(rle, "Data/peat_units_v02/congo_west_half.gpkg"), quiet=TRUE)
divide <- st_difference(st_intersection(st_boundary(grp[grp$rainE, ]), st_boundary(grp[!grp$rainE, ])), st_geometry(west))
lk  <- st_crop(st_read(file.path(rle, "Data/reference/natural_earth/ne_10m_lakes/ne_10m_lakes.shp"), quiet=TRUE), st_bbox(c(xmin=15, ymin=-4.52, xmax=23.4, ymax=3.306), crs=4326))
ulab <- data.frame(x=c(16.55, 17.55, 20.9), y=c(1.55, -2.9, 0.35), lab=c("Rain Fed\n(West)", "Rain Fed\n(East)", "River Fed\n(East)"))
s25 <- snap[snap$test == "Main: 2025, cut-offs 4 / 7.6 / 9.8", ]
sub <- paste(sprintf("%s: high %.0f%%, medium %.0f%%, low %.0f%% (D3 %s)", sub("All three units", "all", s25$unit), s25$high, s25$medium,
                     s25$low_4plus + s25$low_below4, s25$D3), collapse="; ")
p <- ggplot() + geom_sf(data=co, fill="white", color="grey70", linewidth=0.2) + geom_spatraster(data=br, maxcell=5e6) +
  scale_fill_manual(values=setNames(unname(bcol), 1:5), labels=setNames(unname(blab), 1:5), breaks=as.character(1:5),
                    na.value="transparent", na.translate=FALSE, name="FLII 2025", drop=FALSE) +
  geom_sf(data=lk, fill="#c6dbef", color=NA) + geom_sf(data=riv, color="#4a7fb5", linewidth=0.25) +
  geom_sf(data=st_as_sf(st_sfc(cg, crs=4326)), color="grey10", linewidth=0.6) + geom_sf(data=divide, color="grey10", linewidth=0.35) +
  geom_label(data=ulab, aes(x, y, label=lab), size=3, fontface="bold", linewidth=0, fill=alpha("white", 0.75), lineheight=0.9) +
  coord_sf(xlim=c(15, 23.4), ylim=c(-4.52, 3.306), expand=FALSE) +
  labs(title="Criterion D3: Forest Landscape Integrity Index 2025 on Crezee peat, v03 units", x=NULL, y=NULL,
       subtitle=paste(strwrap(sub, 150), collapse="\n"),
       caption="FLII v9 annual (300 m), cells containing Crezee et al. (2022) peat. Integrity thresholds 7.6 / 9.8; relative-severity bands after the Mozambique national RLE.\nThick black line = Congo main stem (West / East units); thin black line = Ruki drainage divide (River Fed / Rain Fed East). DRAFT.") +
  theme_minimal(base_size=10) + guides(fill=guide_legend(ncol=3, byrow=TRUE)) +
  theme(plot.title=element_text(face="bold"), plot.subtitle=element_text(size=8), legend.position="bottom",
        legend.title=element_text(face="bold", size=9), plot.caption=element_text(hjust=0, size=7, color="grey35"),
        axis.text=element_text(size=6), panel.grid=element_line(color="grey93", linewidth=0.2))
ggsave(file.path(fd, "D3_flii_2025_map_v03.png"), p, width=9, height=9.6, dpi=250, bg="white")
cat("done\n")
