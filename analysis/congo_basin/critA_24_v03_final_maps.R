## Criterion A maps on the final setup (9 Dec 2026): as critA_12, but (a) the potential extent is the moderate revised extent
## (open water and natural non-forest removed, critA_19b), and (b) the Chen map is restricted to Crezee peat, where the
## post-2025 projections now apply, with A2a ranges from critA_23. Previous header follows.
## Criterion A illustrative maps (v03 units), one per analysis:
##  1) JRC TMF forest loss 1990-2025, 2) Hansen GFC (>= 30% canopy) forest loss 2000-2025, 3) Chen et al. 2022 SSP-RCP projected
##     forest change 2025-2075 (agreement across 8 scenarios). All within the main potential extent (Crezee peat + 2 km buffer,
##     terra firme > 3.3 m removed). Display on ~250 m cells (5 x 5 Crezee cells).
## Loss maps: net forest decrease per 50 m cell in each period from the annual forest-% series (as used for the rates);
##   a 250 m cell is shown as loss if >= 5% of it lost forest over the record, coloured by the period with the most loss.
suppressPackageStartupMessages({library(terra); library(sf); library(ggplot2); library(tidyterra)})
terraOptions(progress=0, memfrac=0.7); sf_use_s2(FALSE)
rle <- Sys.getenv("CONGO_RLE_DIR", ".")
gd  <- Sys.getenv("CONGO_RLE_GEE_DIR", Sys.glob(path.expand("~/Library/CloudStorage/GoogleDrive-*/My Drive/congo_peat_RLE_A"))[1])
ch  <- Sys.getenv("CHEN_LULC_DIR", "Chen_land_projections")
od  <- file.path(rle, "Data/critA/v03"); fd <- file.path(rle, "Figures/critA"); FACT <- 5; CUT <- 3.3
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

loss_map <- function(p, pat, yrs0, brk, file, title, src) {
  fl <- list.files(gd, pat, full.names=TRUE); fr <- crop(vrt(fl), peat, snap="near"); names(fr) <- paste0("f", yrs0)
  f  <- mask(fr[[paste0("f", brk)]], kp)
  dl <- rast(lapply(seq_len(length(brk) - 1), function(i) max(f[[i]] - f[[i + 1]], 0)))     # % of 50 m cell lost per period
  la <- aggregate(dl, FACT, "sum", na.rm=TRUE) / (FACT^2 * 100)                              # fraction of 250 m cell
  tot <- sum(la); per <- which.max(la)
  fa <- aggregate(f[[length(brk)]], FACT, "mean", na.rm=TRUE)
  np <- length(brk) - 1
  cls <- ifel(tot >= 0.05, per, ifel(fa >= 50, np + 1, np + 2)); cls <- mask(cls, kpa); cls <- as.factor(cls)
  plab <- paste0(head(brk, -1), "-", brk[-1])
  pal  <- c("#fed976", "#fd8d3c", "#e31a1c", "#800026"); pal <- tail(pal, np)
  s  <- ser[ser$product == p & ser$year %in% range(brk), ]
  st <- do.call(rbind, lapply(split(s, s$unit), function(d) data.frame(unit=d$unit[1], loss=diff(rev(d$forest_km2)), pct=100 * (1 - d$forest_km2[2] / d$forest_km2[1]))))
  st <- st[match(c(names(short), "All three units"), st$unit), ]
  sub <- paste0(sprintf("Net forest loss %d-%d: ", brk[1], tail(brk, 1)),
                paste(sprintf("%s %s km2 (%.1f%%)", c(short, "all"), trimws(format(round(st$loss), big.mark=",")), st$pct), collapse="; "))
  g <- base_map(cls, c(pal, "#c7e9c0", "#e3d7bf"), c(plab, "Forest in 2025", "Non-forest / other land cover"), title, sub,
                paste0(src, "\nRevised potential extent = Crezee peat + 2 km buffer minus terra firme > 3.3 m, open water and natural non-forest (savanna / herbaceous wetland).\nLoss shown where >= 5% of a ~250 m cell lost forest; colour = period with most loss. \nThick black line = Congo main stem (West / East units); thin black line = Ruki drainage divide (River Fed / Rain Fed East). DRAFT."),
                "Period of forest loss")
  ggsave(file.path(fd, file), g, width=9, height=9.6, dpi=250, bg="white")
}
loss_map("tmf", "^congo_peatbuf_tmf_forestpct.*\\.tif$", 1990:2025, c(1990, 2000, 2010, 2020, 2025), "A_v03_final_map_tmf_forest_loss.png",
         "Criterion A, main analysis: JRC TMF forest loss in the revised potential peat forest extent, 1990-2025",
         "Source: JRC TMF v1_2025 AnnualChanges; forest = undisturbed + degraded tropical moist forest (December of each year).")
loss_map("hansen30", "^congo_peatbuf_hansen30_forestpct.*\\.tif$", 2000:2025, c(2000, 2010, 2020, 2025), "A_v03_final_map_hansen30_forest_loss.png",
         "Criterion A, sensitivity check: Hansen GFC forest loss in the revised potential peat forest extent, 2000-2025",
         "Source: Hansen et al. Global Forest Change v1.13; forest = >= 30% tree canopy cover in 2000 minus annual tree cover loss.")

## 3) Chen et al. 2022: agreement across the 8 SSP-RCP scenarios on forest change 2025 -> 2075
dirs <- list.dirs(ch, recursive=FALSE)
win  <- project(as.polygons(ext(kpa), crs=crs(kpa)), crs(rast(file.path(dirs[1], list.files(dirs[1], "_2025\\.tif$")))))
chf  <- function(d, y) { r <- rast(file.path(d, list.files(d, sprintf("_%d\\.tif$", y)))); project(crop(r, ext(win) + 5000, snap="out") == 2, kpa, method="near") }
loss <- gain <- 0
for (d in dirs) { a <- chf(d, 2025); z <- chf(d, 2075); loss <- loss + (a & !z); gain <- gain + (!a & z); f25 <- a }
anyf <- f25
cls <- ifel(loss >= 6, 3, ifel(loss >= 3, 2, ifel(loss >= 1, 1, ifel(gain >= 1, 4, ifel(anyf, 5, 6)))))
pka <- aggregate(!is.na(peat), FACT, "max", na.rm=TRUE); pka <- mask(pka, pka, maskvalues=0)
cls <- as.factor(mask(mask(cls, kpa), pka))
cr  <- read.csv(file.path(od, "critA_v03_A_all_final.csv")); cr <- cr[cr$product == "tmf" & grepl("^Chen", cr$form), ]
rg  <- sapply(c(names(short), "All three units"), function(u) sprintf("%.1f to %.1f%%", min(cr$A2a[cr$unit == u]), max(cr$A2a[cr$unit == u])))
g <- base_map(cls, c("#fdae6b", "#e6550d", "#7f2704", "#6baed6", "#c7e9c0", "#e3d7bf"),
              c("Forest lost by 2075 in 1-2 scenarios", "... in 3-5 scenarios", "... in 6-8 scenarios", "Forest gained in >= 1 scenario",
                "Forest in 2025, unchanged", "Non-forest in 2025, unchanged"),
              "Criterion A, scenario check: SSP-RCP projected forest change inside Crezee peat, 2025-2075",
              paste0("Projected forest decline inside Crezee peat 2025-2075 (A2a), 8 scenarios:\n", paste(sprintf("%s %s", c(short, "all"), rg), collapse="; ")),
              "Source: Chen et al. 2022 Sci Data, global 1 km land-use projections under SSP1-1.9 to SSP5-8.5 (forest class). Negative decline = net forest gain.\nNumber of scenarios in which a 1 km forest cell in 2025 is no longer forest in 2075. \nThick black line = Congo main stem (West / East units); thin black line = Ruki drainage divide (River Fed / Rain Fed East). DRAFT.",
              "Scenario agreement")
ggsave(file.path(fd, "A_v03_final_map_chen_ssp_change.png"), g, width=9, height=9.6, dpi=250, bg="white")
cat("done\n")
