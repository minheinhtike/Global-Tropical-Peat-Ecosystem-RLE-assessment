## Criterion A, step 2: terra firme screen for the 2 km peat buffer using FABDEM.
## Height of each pixel above the local peat surface = FABDEM - (median FABDEM of Crezee peat pixels in ~500 m cells,
## smoothed / gap-filled over ~3 km). Distributions for peat pixels vs buffer-ring pixels, overall and by draft unit,
## are used to pick candidate cut-offs above which buffer pixels are treated as terra firme (not potential peat).
## Input: GEE export of FABDEM (decimetres) on the Crezee grid, masked to the 2 km buffer (Google Drive sync).
suppressPackageStartupMessages({library(terra); library(ggplot2)}); terraOptions(progress=0, memfrac=0.7)
rle <- Sys.getenv("CONGO_RLE_DIR", ".")
gd  <- Sys.getenv("CONGO_RLE_GEE_DIR", "congo_peat_RLE_A")
od  <- file.path(rle, "Data/critA"); fd <- file.path(rle, "Figures/critA"); dir.create(fd, showWarnings=FALSE, recursive=TRUE)
units <- c("Rain Fed (West)", "River Fed (West)", "Rain Fed (East)", "River Fed (East)")

peat <- rast(file.path(rle, "Data/peat_units_prototype/tmp_peat.tif"))
dem  <- crop(vrt(list.files(gd, "^congo_peatbuf_fabdem_dm.*\\.tif$", full.names=TRUE)), peat, snap="near")   # export has 1 extra row/col
dem  <- classify(dem, cbind(0, NA)) / 10                # Drive export writes masked (outside 2 km buffer) pixels as 0
stopifnot(compareGeom(dem, peat))
al   <- rast(file.path(od, "unit_alloc_3km.tif"))
inbuf <- !is.na(dem)
ring  <- inbuf & is.na(peat)

## local peat surface
pd   <- mask(dem, peat)
r500 <- aggregate(pd, 11, "median", na.rm=TRUE)                      # ~540 m
ref  <- focal(r500, w=7, fun="median", na.rm=TRUE)                   # ~3.8 km smoothing
for (i in 1:8) ref <- focal(ref, w=3, fun="mean", na.policy="only", na.rm=TRUE)   # extend ~4 km beyond peat
relh <- resample(ref, dem, method="bilinear")
relh <- writeRaster(dem - relh, file.path(od, "height_above_peat_surface_m.tif"), overwrite=TRUE, datatype="FLT4S")

## sample distributions (regular sample, 2 M pixels)
s <- spatSample(c(relh, peat, al, ring), 4e6, "regular", na.rm=FALSE, as.df=TRUE)
names(s) <- c("relh", "peat", "unit", "ring")
s <- s[!is.na(s$relh) & !is.na(s$unit), ]
s$zone <- ifelse(!is.na(s$peat), "Crezee peat", ifelse(s$ring == 1, "2 km buffer ring", NA))
s <- s[!is.na(s$zone), ]; s$unit <- factor(units[s$unit], units)
saveRDS(s, file.path(od, "relh_sample.rds"))

q <- function(d) quantile(d$relh, c(.5, .9, .95, .975, .99), na.rm=TRUE)
qt <- do.call(rbind, lapply(split(s, list(s$zone, s$unit), drop=TRUE), function(d) data.frame(zone=d$zone[1], unit=d$unit[1], n=nrow(d), t(q(d)))))
qt <- rbind(qt, do.call(rbind, lapply(split(s, s$zone), function(d) data.frame(zone=d$zone[1], unit="All", n=nrow(d), t(q(d))))))
names(qt)[4:8] <- c("p50", "p90", "p95", "p97.5", "p99"); qt[4:8] <- round(qt[4:8], 1)
write.csv(qt, file.path(od, "relh_quantiles.csv"), row.names=FALSE); print(qt, row.names=FALSE)

## share of the ring that would be kept as potential peat at candidate cut-offs
cand <- c(1, 2, 3, 5, 7.5, 10)
rk <- do.call(rbind, lapply(cand, function(th) do.call(rbind, lapply(split(s[s$zone != "Crezee peat", ], s$unit[s$zone != "Crezee peat"]),
        function(d) data.frame(cutoff_m=th, unit=d$unit[1], ring_kept_pct=round(100*mean(d$relh <= th), 1))))))
write.csv(rk, file.path(od, "ring_kept_by_cutoff.csv"), row.names=FALSE)
print(reshape(rk, idvar="cutoff_m", timevar="unit", direction="wide"), row.names=FALSE)

p <- ggplot(s, aes(relh, after_stat(density), fill=zone)) +
  geom_histogram(binwidth=0.5, position="identity", alpha=0.55, boundary=0) +
  geom_vline(xintercept=2, linetype="22", linewidth=0.3) + geom_vline(xintercept=5, linewidth=0.3) +
  facet_wrap(~unit, ncol=2) + coord_cartesian(xlim=c(-10, 30)) +
  scale_fill_manual(values=c("Crezee peat"="#1b7837", "2 km buffer ring"="#bf812d"), name=NULL) +
  labs(x="Height above local peat surface (m, FABDEM)", y="Density",
       title="Height above the local peat surface: peat vs 2 km buffer",
       subtitle="Reference surface = median FABDEM of Crezee peat pixels (~500 m cells, ~4 km smoothing). Lines at 2 m and 5 m.") +
  theme_minimal(base_size=11) + theme(legend.position="bottom", plot.title=element_text(face="bold"))
ggsave(file.path(fd, "A_relh_histograms.png"), p, width=10, height=7, dpi=250, bg="white")
cat("done\n")
