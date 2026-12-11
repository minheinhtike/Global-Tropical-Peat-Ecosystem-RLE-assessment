## Map of the 2024 TMF loss spike on ~5 km cells: 2024 loss (km2 per cell) and 2024 vs 2019-2023 mean, from critA_16 outputs.
suppressPackageStartupMessages({library(terra); library(sf); library(ggplot2); library(tidyterra); library(patchwork)})
terraOptions(progress=0); sf_use_s2(FALSE)
rle <- Sys.getenv("CONGO_RLE_DIR", ".")
sd  <- file.path(rle, "Data/critA/v03/spike2024")
r   <- rast(file.path(sd, "loss2024_base_peat_5km.tif")); names(r) <- c("l24", "base", "l24_peat")
co  <- rnaturalearth::ne_countries(scale="medium", returnclass="sf"); co <- co[co$iso_a3 %in% c("COD","COG","CAF","GAB","CMR"), ]
hr  <- st_read(file.path(rle, "Data/peat_units_prototype/hydrorivers_segmented.gpkg"), quiet=TRUE); riv <- hr[hr$UPLAND_SKM >= 20000, ]
lk  <- st_crop(st_read(file.path(rle, "Data/reference/natural_earth/ne_10m_lakes/ne_10m_lakes.shp"), quiet=TRUE), st_bbox(c(xmin=15, ymin=-4.52, xmax=23.4, ymax=3.306), crs=4326))
un  <- st_read(file.path(rle, "Data/peat_units_v03/Congo_Peat_Units_v03.shp"), quiet=TRUE)
towns <- data.frame(n=c("Mbandaka", "Mossaka", "Impfondo", "Lukolela", "Bikoro", "Inongo", "Boende", "Basankusu"),
                    x=c(18.26, 16.80, 18.06, 17.20, 18.12, 18.28, 20.86, 19.80), y=c(0.05, -1.23, 1.62, -1.06, -0.75, -1.95, -0.28, 1.22))
a <- classify(r$l24, cbind(-Inf, 0.05, NA)); x <- r$l24 / max(r$base, 0.05); x <- mask(x, a)
base <- function(rr, sc, title) ggplot() + geom_sf(data=co, fill="white", color="grey70", linewidth=.2) +
  geom_sf(data=un, fill="grey92", color=NA) + geom_spatraster(data=rr) + sc +
  geom_sf(data=lk, fill="#c6dbef", color=NA) + geom_sf(data=riv, color="#4a7fb5", linewidth=.25) +
  geom_point(data=towns, aes(x, y), size=.9) + geom_text(data=towns, aes(x, y, label=n), size=2.4, nudge_y=.13) +
  coord_sf(xlim=c(15, 23.4), ylim=c(-4.52, 3.306), expand=FALSE) + labs(title=title, x=NULL, y=NULL) +
  theme_minimal(base_size=9) + theme(legend.position="bottom", plot.title=element_text(face="bold", size=10), axis.text=element_text(size=6))
p1 <- base(a, scale_fill_viridis_c(option="inferno", direction=-1, trans="sqrt", breaks=c(0.5, 2, 5, 10), na.value="transparent", name="km2 lost in 2024 per ~5 km cell"),
           "TMF forest loss in 2024")
p2 <- base(x, scale_fill_gradientn(colours=c("#fee8c8", "#fdbb84", "#e34a33", "#7f0000"), trans="log10", limits=c(1, 1000), oob=scales::squish,
           na.value="transparent", name="2024 loss / mean 2019-2023 (x)"), "2024 loss relative to 2019-2023")
g <- (p1 | p2) + plot_annotation(title="Where the 2024 TMF forest-loss spike happened (potential peat forest extent, v03 units)",
  caption="JRC TMF v1_2025: forest (classes 1-2) lost between Dec 2023 and Dec 2024, inside Crezee peat + 2 km buffer minus terra firme > 3.3 m. Grey = v03 units. Cells < 0.05 km2 not shown. DRAFT.",
  theme=theme(plot.title=element_text(face="bold"), plot.caption=element_text(hjust=0, size=7, color="grey35")))
ggsave(file.path(rle, "Figures/critA/A_v03_spike2024_map.png"), g, width=13, height=7, dpi=200, bg="white")
