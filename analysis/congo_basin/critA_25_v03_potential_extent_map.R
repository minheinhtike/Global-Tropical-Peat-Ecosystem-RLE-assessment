## Criterion A: map of the final (moderate revised) potential peat forest extent, v03 units (10 Dec 2026).
## Classes: Crezee peat kept; 2 km buffer kept (<= 3.3 m above local peat surface); and what is removed, by reason:
## terra firme (> 3.3 m, FABDEM), open water, natural non-forest (savanna / herbaceous wetland; v2 categories 2-3, critA_19b).
## Water / natural non-forest are only removed where TMF never mapped forest 1990-2025 (see critA_19b); applied inside peat too.
## Base layers and helper from critA_24.
src <- readLines("critA_24_v03_final_maps.R"); eval(parse(text=src[1:(grep("^loss_map <- function", src) - 1)]))
nn  <- nnf; nn[is.na(nn)] <- 0
inpot <- b == 0 | b == 102 | (b <= 100 & (b - 1) / 10 <= CUT + 1e-9)
cls <- ifel(is.na(b), NA, ifel(!inpot, 3, ifel(nn == 1, 4, ifel(nn %in% 2:3, 5, ifel(b == 0, 1, 2)))))
ar  <- zonal(cellSize(cls, unit="km"), cls, "sum", na.rm=TRUE); ar <- setNames(ar[[2]], ar[[1]]); print(round(ar))
write.csv(data.frame(class=names(ar), km2=round(ar, 1)), file.path(od, "potential_extent_final_classes_km2.csv"), row.names=FALSE)
ca  <- as.factor(aggregate(cls, FACT, "modal", na.rm=TRUE))
ext_tot <- ar[["1"]] + ar[["2"]]
lab <- c(sprintf("Crezee peat kept (%s km2)", format(round(ar[["1"]]), big.mark=",")),
         sprintf("2 km buffer kept, <= 3.3 m above peat surface (%s km2)", format(round(ar[["2"]]), big.mark=",")),
         sprintf("Removed: terra firme > 3.3 m (%s km2)", format(round(ar[["3"]]), big.mark=",")),
         sprintf("Removed: open water (%s km2)", format(round(ar[["4"]]), big.mark=",")),
         sprintf("Removed: natural non-forest, savanna / herbaceous wetland (%s km2)", format(round(ar[["5"]]), big.mark=",")))
g <- base_map(ca, c("#1b7837", "#fdb863", "#b2abd2", "#2c7fb8", "#d6604d"), lab,
              "Criterion A: revised potential peat forest extent (v03 units)",
              sprintf("Crezee peat + 2 km buffer, minus terra firme, open water and natural non-forest: %s km2 (%.2f Mha)", format(round(ext_tot), big.mark=","), ext_tot / 1e4),
              paste0("Terra firme = FABDEM height > 3.3 m above the local peat surface (p95 of Crezee peat). Open water (JRC Global Surface Water) and natural non-forest\n",
                     "(Crezee savanna, GLC_FCS30D 1985 grassland / shrub / wetland, confirmed or not contradicted by 1972-80 Landsat MSS) are removed only where JRC TMF\n",
                     "never mapped forest 1990-2025 and there is no sign of former forest or human use. Areas over the whole mapped window. Displayed on ~250 m cells (majority class).\n",
                     "Thick black line = Congo main stem (West / East units); thin black line = Ruki drainage divide (River Fed / Rain Fed East). DRAFT."),
              NULL) + guides(fill=guide_legend(ncol=2, byrow=TRUE))
ggsave(file.path(fd, "A_v03_final_potential_extent_map.png"), g, width=9, height=9.8, dpi=250, bg="white")
cat("done\n")
