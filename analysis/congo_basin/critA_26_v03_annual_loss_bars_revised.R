## Annual forest loss bars (as critA_15) on the moderate revised potential extent: forest recorded by each product in the
## removed open-water / natural non-forest pixels (v2 categories 1-3, inside the 3.3 m potential extent) is taken off the series.
## TMF should be ~0 there by construction (pixels never TMF forest); Hansen >= 30% tree cover may record some.
suppressPackageStartupMessages({library(terra); library(ggplot2)}); terraOptions(progress=0, memfrac=0.7)
rle <- Sys.getenv("CONGO_RLE_DIR", ".")
gd  <- Sys.getenv("CONGO_RLE_GEE_DIR", Sys.glob(path.expand("~/Library/CloudStorage/GoogleDrive-*/My Drive/congo_peat_RLE_A"))[1])
od  <- file.path(rle, "Data/critA/v03"); CUT <- 3.3
peat <- rast(file.path(rle, "Data/peat_units_prototype/tmp_peat.tif"))
zone <- rast(file.path(od, "zone_unit_heightband_v03.tif")); b <- zone %% 1000
nnf <- crop(vrt(list.files(gd, "^congo_peatbuf_natural_nonforest_cat_v2.*\\.tif$", full.names=TRUE)), peat, snap="near")
rm_ <- (b == 0 | b == 102 | (b <= 100 & (b - 1) / 10 <= CUT + 1e-9)) & (nnf %in% 1:3)
zq  <- ifel(rm_, ifel(b == 0, 1, 2), NA)                                     # removed pixels: 1 inside peat, 2 buffer
csz <- cellSize(peat, unit="km", transform=TRUE)
prods <- list(tmf=list(pat="^congo_peatbuf_tmf_forestpct.*\\.tif$", yrs=1990:2025),
              hansen30=list(pat="^congo_peatbuf_hansen30_forestpct.*\\.tif$", yrs=2000:2025))
rf_csv <- file.path(od, "natural_nonforest_removed_forest_series.csv")
if (file.exists(rf_csv)) rmf <- read.csv(rf_csv) else {
rmf <- do.call(rbind, lapply(names(prods), function(p) {
  fr <- crop(vrt(list.files(gd, prods[[p]]$pat, full.names=TRUE)), peat, snap="near"); yy <- prods[[p]]$yrs
  z <- zonal(fr * csz / 100, zq, "sum", na.rm=TRUE)
  do.call(rbind, lapply(seq_len(nrow(z)), function(i) data.frame(product=p, part=c("peat", "buffer")[z[i, 1]], year=yy, removed_forest_km2=unlist(z[i, -1]))))
}))
write.csv(rmf, rf_csv, row.names=FALSE) }
print(aggregate(removed_forest_km2 ~ product + part, rmf[rmf$year %in% c(2000, 2025), ], range))

s <- read.csv(file.path(od, "critA_v03_forest_series.csv")); s <- s[s$unit == "All three units", ]
PV <- grep("\\(main\\)", unique(s$variant), value=TRUE); QV <- "Crezee peat only (no buffer)"
rlab <- "Rest of potential extent (2 km buffer, not terra firme, water or natural non-forest)"
d <- do.call(rbind, lapply(names(prods), function(p) {
  P <- s[s$product == p & s$variant == PV, ]; P <- P[order(P$year), ]; Q <- s[s$product == p & s$variant == QV, ]; Q <- Q[order(Q$year), ]
  rp <- rmf[rmf$product == p & rmf$part == "peat", ]; rb <- rmf[rmf$product == p & rmf$part == "buffer", ]
  Qr <- Q$forest_km2 - rp$removed_forest_km2[match(Q$year, rp$year)]
  Pr <- P$forest_km2 - rp$removed_forest_km2[match(P$year, rp$year)] - rb$removed_forest_km2[match(P$year, rb$year)]
  lp <- -diff(Pr); lq <- -diff(Qr)
  rbind(data.frame(product=p, year=P$year[-1], part="Inside Crezee peat", km2=lq), data.frame(product=p, year=P$year[-1], part=rlab, km2=lp - lq))
}))
old <- read.csv(file.path(od, "critA_v03_annual_loss_by_extent.csv")); old$product <- ifelse(grepl("TMF", old$product), "tmf", "hansen30")
cmp <- merge(aggregate(km2 ~ product + year, d, sum), aggregate(km2 ~ product + year, old, sum), by=c("product", "year"), suffixes=c("_new", "_old"))
cat("max |change| in annual loss (km2):\n"); cmp$diff <- cmp$km2_new - cmp$km2_old; print(aggregate(diff ~ product, cmp, range)); print(cmp[cmp$year %in% c(2010, 2020, 2024, 2025), ])
write.csv(d, file.path(od, "critA_v03_annual_loss_by_extent_revised.csv"), row.names=FALSE)
d$product <- factor(d$product, c("tmf", "hansen30"), c("JRC TMF v1_2025 (undisturbed + degraded forest lost)", "Hansen GFC v1.13 (tree cover >= 30%)"))
d$part <- factor(d$part, c(rlab, "Inside Crezee peat"))
tot <- aggregate(km2 ~ product + year, d, sum); pk <- aggregate(km2 ~ product + year, d[d$part == "Inside Crezee peat", ], sum)
lab <- merge(tot[tot$year == 2024, ], pk[pk$year == 2024, ], by=c("product", "year"), suffixes=c("_tot", "_peat"))
lab$txt <- sprintf("2024: %s km2\n(%s inside peat)", format(round(lab$km2_tot), big.mark=","), round(lab$km2_peat))
g <- ggplot(d, aes(year, km2, fill=part)) +
  geom_col(width=0.75, color="white", linewidth=0.25) +
  geom_text(data=lab, aes(year - 0.7, km2_tot, label=txt), inherit.aes=FALSE, hjust=1, vjust=1, size=3.1, color="grey20", lineheight=0.9) +
  facet_wrap(~product, ncol=1) +
  scale_fill_manual(values=setNames(c("#2c6fa6", "#a6cf98"), c("Inside Crezee peat", rlab)), name=NULL, breaks=c("Inside Crezee peat", rlab)) +
  scale_x_continuous(breaks=seq(1990, 2025, 5), expand=expansion(add=0.6)) +
  scale_y_continuous(labels=scales::comma, expand=expansion(mult=c(0, 0.05))) +
  labs(x=NULL, y="Forest loss (km2 per year)",
       title="Annual forest loss in the revised potential peat forest extent, all three v03 units",
       subtitle="Revised potential extent = Crezee peat + 2 km buffer, minus terra firme > 3.3 m, open water and natural non-forest.\nBlue = loss inside Crezee peat (basis for projections after 2025).",
       caption="Loss = fall in forest area from the previous year (TMF: classes 1-2 to any other class; Hansen: stand-replacing loss). DRAFT.") +
  theme_minimal(base_size=10.5) +
  theme(legend.position="top", legend.justification="left", panel.grid.minor=element_blank(), panel.grid.major.x=element_blank(),
        plot.title=element_text(face="bold"), strip.text=element_text(face="bold", hjust=0),
        plot.caption=element_text(hjust=0, color="grey40", size=8))
for (e in c("png", "pdf")) ggsave(file.path(rle, paste0("Figures/critA/A_v03_final_annual_loss_bars.", e)), g, width=10, height=7.3, dpi=220, bg="white")
cat("done\n")
