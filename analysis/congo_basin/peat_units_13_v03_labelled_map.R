## v03 units map with place names, river and lake names (for slides / orientation).
## Names: Natural Earth 1:10m populated places, rivers + lake centrelines, lakes (public domain; Data/reference/natural_earth).
## A few names missing from Natural Earth are added by hand (HAND_* below, approximate positions; please check).
suppressPackageStartupMessages({library(terra); library(sf); library(ggplot2); library(tidyterra); library(ggrepel); library(dplyr)})
terraOptions(progress=0); sf_use_s2(FALSE)
rle <- Sys.getenv("CONGO_RLE_DIR", ".")
out <- file.path(rle, "Data/peat_units_v03"); ne <- file.path(rle, "Data/reference/natural_earth")
XL <- c(15, 23.4); YL <- c(-4.52, 3.306)
bb <- st_bbox(c(xmin=XL[1], xmax=XL[2], ymin=YL[1], ymax=YL[2]), crs=4326)

unit <- rast(file.path(out, "congo_peat_units_v03.tif"))
res  <- read.csv(file.path(out, "congo_peat_units_v03_areas.csv"))
grp  <- st_read(file.path(out, "east_split_ruki_confluence_hybas08.gpkg"), quiet=TRUE)
west <- st_read(file.path(rle, "Data/peat_units_v02/congo_west_half.gpkg"), quiet=TRUE)
divide <- st_difference(st_intersection(st_boundary(grp[grp$rainE, ]), st_boundary(grp[!grp$rainE, ])), st_geometry(west))
hr  <- st_read(file.path(rle, "Data/peat_units_prototype/hydrorivers_segmented.gpkg"), quiet=TRUE)
cg  <- st_line_merge(st_union(hr[hr$river_id == 11117057, ])); riv <- hr[hr$UPLAND_SKM >= 5000, ]
co  <- rnaturalearth::ne_countries(scale="medium", returnclass="sf"); co <- co[co$iso_a3 %in% c("COD","COG","CAF","GAB","CMR"), ]

## names
pl <- st_crop(st_read(file.path(ne, "ne_10m_populated_places/ne_10m_populated_places.shp"), quiet=TRUE), bb)
pl <- pl[!(pl$NAME %in% c("Moloundou", "Binga", "Ilebo", "Gemena")), c("NAME")]          # edge-of-window towns, away from the peat
HAND_TOWNS <- data.frame(NAME=c("Epena", "Bikoro", "Lukolela", "Mossaka"),
                         x=c(17.48, 18.12, 17.18, 16.80), y=c(1.37, -0.75, -1.06, -1.23))   # added by hand: check positions
pl <- rbind(pl, st_as_sf(HAND_TOWNS, coords=c("x", "y"), crs=4326))
pl$cap <- pl$NAME %in% c("Brazzaville", "Kinshasa")
lk <- st_crop(st_read(file.path(ne, "ne_10m_lakes/ne_10m_lakes.shp"), quiet=TRUE), bb)
lk <- lk[lk$name %in% c("Lac Tumba", "Lac Mai-Ndombe"), ]
rv <- st_crop(st_read(file.path(ne, "ne_10m_rivers_lake_centerlines/ne_10m_rivers_lake_centerlines.shp"), quiet=TRUE), bb)
rv <- rv[!is.na(rv$name) & rv$featurecla == "River", ]
## one label per river, at a chosen fraction along its longest in-window part, rotated to follow the line
RPOS <- c(Ubangi=0.55, Sangha=0.45, Ruki=0.5, Busira=0.5, Tshuapa=0.35, Kasai=0.5, Fimi=0.5, Lukenie=0.25, Alima=0.5,
          Lokoro=0.5, Mongala=0.6, Lua=0.5, Kwilu=0.6, Kwango=0.6, Sankuru=0.5, Dja=0.5)
rl <- do.call(rbind, lapply(names(RPOS), function(n) {
  u0 <- st_union(rv[rv$name == n, ]); if (length(u0) == 0 || st_is_empty(u0)) return(NULL); g <- st_cast(st_line_merge(st_cast(u0, "MULTILINESTRING")), "LINESTRING"); if (length(g) == 0) return(NULL)
  g <- st_transform(g, 3857); g <- g[which.max(st_length(g))]
  p <- st_coordinates(st_transform(st_line_sample(g, sample=c(max(0, RPOS[[n]] - 0.03), RPOS[[n]], min(1, RPOS[[n]] + 0.03))), 4326))
  a <- atan2(p[3, 2] - p[1, 2], p[3, 1] - p[1, 1]) * 180 / pi; if (a > 90) a <- a - 180; if (a < -90) a <- a + 180
  data.frame(name=n, x=p[2, 1], y=p[2, 2], angle=a) }))
HAND_RIVERS <- data.frame(name=c("Likouala-aux-Herbes", "Likouala-Mossaka", "Lulonga", "Lopori", "Maringa", "Congo"),
                          x=c(17.35, 16.55, 18.95, 20.35, 20.35, 20.6), y=c(0.85, 0.35, 0.85, 1.44, 0.85, 2.13), angle=c(75, 70, 25, 5, 15, 5))   # added by hand: check positions
rl <- rbind(rl, HAND_RIVERS)
rl$name[rl$name == "Congo"] <- "Congo River"

lbl  <- sprintf("%s (%.2f Mha)", res$unit, res$area_Mha)
ur   <- unit; levels(ur) <- data.frame(value=1:3, unit=lbl)
cols <- setNames(c("#1b7837", "#2166ac", "#92c5de"), lbl)
ctry <- data.frame(lab=c("REPUBLIC OF\nTHE CONGO", "DEMOCRATIC REPUBLIC\nOF THE CONGO", "CAMEROON"),
                   x=c(15.6, 21.9, 15.35), y=c(-2.75, -1.2, 3.05))
p <- ggplot() + geom_spatraster(data=ur, maxcell=4e6) +
  scale_fill_manual(values=cols, breaks=lbl, na.value="transparent", name=NULL, na.translate=FALSE) +
  geom_sf(data=lk, fill="#c6dbef", color="#6baed6", linewidth=0.2) +
  geom_sf(data=riv, aes(linewidth=UPLAND_SKM), color="#9ecae1", show.legend=FALSE) + scale_linewidth(range=c(0.15, 0.7)) +
  geom_sf(data=st_as_sf(st_sfc(cg, crs=4326)), color="#08306b", linewidth=0.9) +
  geom_sf(data=divide, color="black", linewidth=0.55) +
  geom_sf(data=co, fill=NA, color="grey30", linewidth=0.25) +
  geom_text(data=ctry, aes(x, y, label=lab), size=2.6, color="grey45", fontface="bold", lineheight=0.9) +
  geom_text_repel(data=rl, aes(x, y, label=name, angle=angle), size=2.5, color="#08519c", fontface="italic",
                  bg.color="white", bg.r=0.12, force=0, min.segment.length=Inf, seed=1) +
  geom_text_repel(data=data.frame(name=c("Lac Tumba", "Lac Mai-Ndombe"), x=c(17.95, 18.95), y=c(-0.5, -1.72)), aes(x, y, label=name), size=2.6,
                  color="#08519c", fontface="italic", bg.color="white", bg.r=0.12, force=0, min.segment.length=Inf) +
  geom_sf(data=pl, shape=21, fill="white", color="black", size=1.4, stroke=0.5) +
  geom_text_repel(data=cbind(st_drop_geometry(pl), st_coordinates(pl)), aes(X, Y, label=NAME, fontface=ifelse(cap, "bold", "plain")),
                  size=2.8, color="black", bg.color="white", bg.r=0.15, box.padding=0.25, point.padding=0.15,
                  min.segment.length=0.3, segment.size=0.2, seed=2) +
  coord_sf(xlim=XL, ylim=YL, expand=FALSE) +
  labs(title="Draft Congo Basin peat forest units (v03)",
       subtitle="West merged; East split at the Ruki confluence by drainage (black line).", x=NULL, y=NULL,
       caption=paste0("Extent: Crezee et al. (2022) most-likely peat swamp classes (", sprintf("%.2f", sum(res$area_Mha)), " Mha). West / East: Congo main stem (HydroRIVERS).\n",
                      "East: peat draining to the Congo at or above the Ruki confluence (Mbandaka) = River Fed; below it (Lake Tumba, Kasai incl. Lake Mai-Ndombe) = Rain Fed.\n",
                      "Drainage from HydroBASINS v1c level 8 (Lehner & Grill 2013). Names: Natural Earth. DRAFT.")) +
  theme_minimal(base_size=11) +
  theme(legend.position="bottom", legend.text=element_text(size=8.5), panel.grid=element_line(color="grey90", linewidth=0.2),
        plot.caption=element_text(hjust=0, size=6.5, color="grey35"), plot.title=element_text(face="bold"), plot.subtitle=element_text(size=9)) +
  guides(fill=guide_legend(ncol=1))
ggsave(file.path(rle, "Maps/congo_peat_units_v03_map_labelled.png"), p, width=10, height=10.6, dpi=300, bg="white")
cat("done\n")
