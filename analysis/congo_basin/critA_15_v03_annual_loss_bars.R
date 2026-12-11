## Annual forest loss (km2) in the potential peat forest extent, split into loss inside Crezee peat and loss in the rest of the
## potential extent (2 km buffer minus terra firme > 3.3 m), all three v03 units; JRC TMF (1991-2025) and Hansen >= 30% (2001-2025).
suppressPackageStartupMessages(library(ggplot2))
rle <- Sys.getenv("CONGO_RLE_DIR", ".")
s <- read.csv(file.path(rle, "Data/critA/v03/critA_v03_forest_series.csv")); s <- s[s$unit == "All three units", ]
PV <- grep("\\(main\\)", unique(s$variant), value=TRUE); QV <- "Crezee peat only (no buffer)"
d <- do.call(rbind, lapply(unique(s$product), function(p) {
  P <- s[s$product == p & s$variant == PV, ]; P <- P[order(P$year), ]; Q <- s[s$product == p & s$variant == QV, ]; Q <- Q[order(Q$year), ]
  lp <- -diff(P$forest_km2); lq <- -diff(Q$forest_km2)
  rbind(data.frame(product=p, year=P$year[-1], part="Inside Crezee peat", km2=lq),
        data.frame(product=p, year=P$year[-1], part="Rest of potential extent (2 km buffer, not terra firme)", km2=lp - lq))
}))
d$product <- factor(d$product, c("tmf", "hansen30"), c("JRC TMF v1_2025 (undisturbed + degraded forest lost)", "Hansen GFC v1.13 (tree cover >= 30%)"))
d$part <- factor(d$part, rev(unique(d$part)))
tot <- aggregate(km2 ~ product + year, d, sum); pk <- aggregate(km2 ~ product + year, d[d$part == "Inside Crezee peat", ], sum)
lab <- merge(tot[tot$year == 2024, ], pk[pk$year == 2024, ], by=c("product", "year"), suffixes=c("_tot", "_peat"))
lab$txt <- sprintf("2024: %s km2\n(%s inside peat)", format(round(lab$km2_tot), big.mark=","), round(lab$km2_peat))
write.csv(d, file.path(rle, "Data/critA/v03/critA_v03_annual_loss_by_extent.csv"), row.names=FALSE)
g <- ggplot(d, aes(year, km2, fill=part)) +
  geom_col(width=0.75, color="white", linewidth=0.25) +
  geom_text(data=lab, aes(year - 0.7, km2_tot, label=txt), inherit.aes=FALSE, hjust=1, vjust=1, size=3.1, color="grey20", lineheight=0.9) +
  facet_wrap(~product, ncol=1) +
  scale_fill_manual(values=setNames(c("#2c6fa6", "#a6cf98"), c("Inside Crezee peat", "Rest of potential extent (2 km buffer, not terra firme)")), name=NULL, breaks=levels(d$part)[2:1]) +
  scale_x_continuous(breaks=seq(1990, 2025, 5), expand=expansion(add=0.6)) +
  scale_y_continuous(labels=scales::comma, expand=expansion(mult=c(0, 0.05))) +
  labs(x=NULL, y="Forest loss (km2 per year)",
       title="Annual forest loss in the potential peat forest extent, all three v03 units",
       subtitle="Potential extent = Crezee peat + 2 km buffer, terra firme > 3.3 m removed. Blue = loss inside Crezee peat (basis for projections after 2025).",
       caption="Loss = fall in forest area from the previous year (TMF: classes 1-2 to any other class; Hansen: stand-replacing loss). DRAFT.") +
  theme_minimal(base_size=10.5) +
  theme(legend.position="top", legend.justification="left", panel.grid.minor=element_blank(), panel.grid.major.x=element_blank(),
        plot.title=element_text(face="bold"), strip.text=element_text(face="bold", hjust=0),
        plot.caption=element_text(hjust=0, color="grey40", size=8))
for (e in c("png", "pdf")) ggsave(file.path(rle, paste0("Figures/critA/A_v03_annual_loss_bars.", e)), g, width=10, height=7, dpi=220, bg="white")
