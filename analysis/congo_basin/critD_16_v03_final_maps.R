## Criterion D main map on the final setup (10 Dec 2026): as critD_11 map 1, but on the moderate revised potential extent
## (open water and natural non-forest removed, critA_19b / critA_24). The severity-type map (critD_11 map 2) covers Crezee peat only
## and is unchanged; Min's map (3) is dropped. Previous header follows.
## Criterion D illustrative maps (v03 units), same layout as the Criterion A maps (critA_12):
##  1) main analysis: TMF degradation of remaining forest, coloured by the period in which it first appeared (critD_06 series)
##  2) severity sensitivity: TMF transition subtypes on Crezee peat - short, long and repeated degradation
##  3) Min Hein Htike's Indonesia method: severity tiers from the TMF transition map main classes (critD_09 export)
## Base layers and map helper as in critA_12 (main potential extent, unit divides, ~250 m display cells).
suppressPackageStartupMessages({library(terra); library(sf); library(ggplot2); library(tidyterra)})
terraOptions(progress=0, memfrac=0.7); sf_use_s2(FALSE)
rle <- Sys.getenv("CONGO_RLE_DIR", ".")
gd  <- Sys.getenv("CONGO_RLE_GEE_DIR", Sys.glob(path.expand("~/Library/CloudStorage/GoogleDrive-*/My Drive/congo_peat_RLE_A"))[1])
od  <- file.path(rle, "Data/critA/v03"); fd <- file.path(rle, "Figures/critD"); FACT <- 5; CUT <- 3.3
peat <- rast(file.path(rle, "Data/peat_units_prototype/tmp_peat.tif"))
zr  <- rast(file.path(od, "zone_unit_heightband_v03.tif")); b <- zr %% 1000
nnf <- crop(vrt(list.files(gd, "^congo_peatbuf_natural_nonforest_cat_v2.*\\.tif$", full.names=TRUE)), peat, snap="near")
kp  <- (b == 0 | b == 102 | (b <= 100 & (b - 1) / 10 <= CUT + 1e-9)) & !(nnf %in% 1:3); kp <- mask(kp, kp, maskvalues=0)   # 1 inside extent, else NA
kpa <- aggregate(kp, FACT, "max", na.rm=TRUE)                                                         # 250 m cells touching extent

## base layers
un  <- st_read(file.path(rle, "Data/peat_units_v03/Congo_Peat_Units_v03.shp"), quiet=TRUE)
grp <- st_read(file.path(rle, "Data/peat_units_v03/east_split_ruki_confluence_hybas08.gpkg"), quiet=TRUE)
west <- st_read(file.path(rle, "Data/peat_units_v02/congo_west_half.gpkg"), quiet=TRUE)
divide <- st_difference(st_intersection(st_boundary(grp[grp$rainE, ]), st_boundary(grp[!grp$rainE, ])), st_geometry(west))
co  <- rnaturalearth::ne_countries(scale="medium", returnclass="sf"); co <- co[co$iso_a3 %in% c("COD","COG","CAF","GAB","CMR"), ]
hr  <- st_read(file.path(rle, "Data/peat_units_prototype/hydrorivers_segmented.gpkg"), quiet=TRUE); riv <- hr[hr$UPLAND_SKM >= 20000, ]; cg <- st_line_merge(st_union(hr[hr$river_id == 11117057, ]))
lk  <- st_crop(st_read(file.path(rle, "Data/reference/natural_earth/ne_10m_lakes/ne_10m_lakes.shp"), quiet=TRUE), st_bbox(c(xmin=15, ymin=-4.52, xmax=23.4, ymax=3.306), crs=4326))
ser <- read.csv(file.path(od, "critA_v03_forest_series.csv")); ser <- ser[grepl("\\(main\\)", ser$variant), ]
ulab <- data.frame(x=c(16.55, 17.55, 20.9), y=c(1.55, -2.9, 0.35), lab=c("Rain Fed\n(West)", "Rain Fed\n(East)", "River Fed\n(East)"))
short <- c("Predominantly Rain Fed (West)"="Rain Fed (W)", "Predominantly Rain Fed (East)"="Rain Fed (E)", "Predominantly River Fed (East)"="River Fed (E)")

base_map <- function(r, vals, labs, title, subtitle, caption, legend_title) {
  ggplot() + geom_sf(data=co, fill="white", color="grey70", linewidth=0.2) +
    geom_spatraster(data=r, maxcell=6e6) +
    scale_fill_manual(values=setNames(vals, seq_along(vals)), labels=setNames(labs, seq_along(vals)), breaks=as.character(seq_along(vals)),
                      na.value="transparent", na.translate=FALSE, name=legend_title, drop=FALSE) +
    geom_sf(data=lk, fill="#c6dbef", color=NA) + geom_sf(data=riv, color="#4a7fb5", linewidth=0.25) +
    geom_sf(data=st_as_sf(st_sfc(cg, crs=4326)), color="grey10", linewidth=0.6) + geom_sf(data=divide, color="grey10", linewidth=0.35) +
    geom_label(data=ulab, aes(x, y, label=lab), size=3, fontface="bold", linewidth=0, fill=alpha("white", 0.75), lineheight=0.9) +
    coord_sf(xlim=c(15, 23.4), ylim=c(-4.52, 3.306), expand=FALSE) +
    labs(title=title, subtitle=subtitle, caption=caption, x=NULL, y=NULL) +
    theme_minimal(base_size=10) + guides(fill=guide_legend(ncol=3, byrow=TRUE)) +
    theme(plot.title=element_text(face="bold"), plot.subtitle=element_text(size=8.5), legend.position="bottom",
          legend.title=element_text(face="bold", size=9), plot.caption=element_text(hjust=0, size=7, color="grey35"),
          axis.text=element_text(size=6), panel.grid=element_line(color="grey93", linewidth=0.2))
}


dd  <- file.path(rle, "Data/critD/v03")
## 1) main: period in which degradation first appeared (increase in the cumulative degraded share of each 50 m cell)
brk <- c(1990, 2000, 2010, 2020, 2025)
dg  <- crop(vrt(list.files(gd, "^congo_peatbuf_tmf_degradation_cum.*\\.tif$", full.names=TRUE)), peat, snap="near")
names(dg) <- as.vector(rbind(paste0("d1_", 1990:2025), paste0("d2_", 1990:2025)))
d1  <- mask(dg[[paste0("d1_", brk)]], kp)
inc <- rast(c(list(d1[[1]]), lapply(2:length(brk), function(i) max(d1[[i]] - d1[[i - 1]], 0))))   # in 1990 + per period
ia  <- aggregate(inc, FACT, "sum", na.rm=TRUE) / (FACT^2 * 100)
fr  <- crop(vrt(list.files(gd, "^congo_peatbuf_tmf_forestpct.*\\.tif$", full.names=TRUE)), peat, snap="near")
fa  <- aggregate(mask(fr[[36]], kp), FACT, "mean", na.rm=TRUE)
cls <- ifel(sum(ia) >= 0.05, which.max(ia), ifel(fa >= 50, 6, 7)); cls <- as.factor(mask(cls, kpa))
ser <- read.csv(file.path(dd, "critD_v03_final_series.csv")); ser <- ser[ser$extent == "P" & ser$year == 2025, ]
ser <- ser[match(c(names(short), "All three units"), ser$unit), ]
g <- base_map(cls, c("#efe1f2", "#c6a9d6", "#9e72bf", "#6a3d9a", "#3f007d", "#c7e9c0", "#e3d7bf"),
  c("Degraded by 1990", "1990-2000", "2000-2010", "2010-2020", "2020-2025", "Undisturbed forest in 2025", "Non-forest (incl. deforested)"),
  "Criterion D, main analysis: TMF forest degradation in the revised potential peat forest extent, 1990-2025",
  paste0("Share of remaining forest degraded in 2025: ", paste(sprintf("%s %.1f%%", c(short, "all"), ser$s1), collapse="; ")),
  "Source: JRC TMF v1_2025 AnnualChanges; degraded = forest canopy disturbed but not cleared (class 2), cumulative since 1990.\nRevised potential extent = Crezee peat + 2 km buffer minus terra firme > 3.3 m, open water and natural non-forest.\nDegradation shown where >= 5% of a ~250 m cell became degraded; colour = period with most new degradation.\nThick black line = Congo main stem (West / East units); thin black line = Ruki drainage divide (River Fed / Rain Fed East). DRAFT.",
  "Period degradation first appeared")
ggsave(file.path(fd, "D_v03_final_map_tmf_degradation_period.png"), g, width=9, height=9.6, dpi=250, bg="white")

cat("done\n")
