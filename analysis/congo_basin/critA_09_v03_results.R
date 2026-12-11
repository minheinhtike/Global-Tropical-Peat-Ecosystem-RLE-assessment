## Criterion A on the v03 units, with the workshop revisions:
##  - forest products: JRC TMF v1_2025 (main, 1990-2025) and Hansen GFC v1.13 at >= 30% canopy cover (sensitivity, 2000-2025)
##  - three extrapolation forms from the observed series:
##      linear       constant absolute loss (km2/yr) from the end points                       -> lower bound
##      prop_exp     constant proportional loss (%/yr) from the end points (decelerating)        -> as previously reported
##      accel_exp    annual loss grows exponentially, L(t) = a*exp(b*t), fitted to the observed annual
##                   losses (quasi-Poisson GLM, log link); recognises the recent acceleration     -> upper bound
##    Inside the observed window the observed forest area is used; extrapolation only outside it.
## A1 = 1975 -> 2025, A2a = 2025 -> 2075, A2b = 1990 -> 2040. Thresholds CR >= 80%, EN >= 50%, VU >= 30%.
suppressPackageStartupMessages({library(ggplot2)})
rle <- Sys.getenv("CONGO_RLE_DIR", ".")
od  <- file.path(rle, "Data/critA/v03"); fd <- file.path(rle, "Figures/critA"); dir.create(fd, showWarnings=FALSE)
qt  <- read.csv(file.path(rle, "Data/critA/relh_quantiles.csv"))
cut_main <- round(qt$p95[qt$zone == "Crezee peat" & qt$unit == "All"], 1)
un  <- c("Predominantly Rain Fed (West)", "Predominantly Rain Fed (East)", "Predominantly River Fed (East)")
short <- c("Rain Fed (West)", "Rain Fed (East)", "River Fed (East)"); ALL <- "All three units"
variants <- c("Crezee peat only (no buffer)"=-Inf, "2 km buffer, terra firme > 2 m removed"=2, MAIN=cut_main,
              "2 km buffer, terra firme > 5 m removed"=5, "2 km buffer, no terra firme removal"=Inf)
names(variants)[3] <- MAIN <- sprintf("2 km buffer, terra firme > %.1f m removed (main)", cut_main)
keep <- function(band, cut) band == 0 | (band == 102 & cut > -Inf) | (band <= 100 & (band - 1) / 10 <= cut + 1e-9) | (band == 101 & is.infinite(cut) & cut > 0)
prod_lab <- c(tmf="JRC TMF (undisturbed + degraded)", hansen30="Hansen GFC, canopy cover >= 30%")

series <- do.call(rbind, lapply(names(prod_lab), function(p) {
  f <- file.path(od, sprintf("%s_forest_by_unit_heightband_v03.rds", p)); if (!file.exists(f)) return(NULL)
  z <- readRDS(f); fc <- grep("^f[0-9]{4}$", names(z), value=TRUE); yrs <- as.integer(sub("f", "", fc))
  s <- do.call(rbind, lapply(names(variants), function(v) do.call(rbind, lapply(1:3, function(k) {
    d <- z[z$unit == k & keep(z$band, variants[[v]]), ]
    data.frame(product=p, variant=v, unit=un[k], year=yrs, extent_km2=sum(d$area_km2), forest_km2=colSums(d[fc]))
  }))))
  a <- aggregate(cbind(extent_km2, forest_km2) ~ product + variant + year, s, sum); a$unit <- ALL
  rbind(s, a[names(s)])
}))
write.csv(series, file.path(od, "critA_v03_forest_series.csv"), row.names=FALSE)

cat_of <- function(x) ifelse(x >= 80, "CR", ifelse(x >= 50, "EN", ifelse(x >= 30, "VU", "LC")))
models <- c("linear", "prop_exp", "accel_exp")
proj_fun <- function(d) {                       # returns list of F(t) functions + fitted parameters
  y <- d$year; Fo <- d$forest_km2; A <- d$extent_km2[1]; y0 <- min(y); y1 <- max(y); F0 <- Fo[1]; F1 <- Fo[length(Fo)]
  obs <- function(t) Fo[match(t, y)]
  r <- (F0 - F1) / (y1 - y0); k <- log(F1 / F0) / (y1 - y0)
  L <- pmax(0, -diff(Fo)); ty <- y[-1] - 2000
  g <- suppressWarnings(glm(L ~ ty, family=quasipoisson)); a <- exp(coef(g)[[1]]); b <- coef(g)[[2]]
  Lf <- function(s) a * exp(b * (s - 2000))
  wrap <- function(ext) function(t) sapply(t, function(tt) min(A, max(0, if (tt >= y0 && tt <= y1) obs(tt) else ext(tt))))
  list(linear  = wrap(function(t) if (t > y1) F1 - r * (t - y1) else F0 + r * (y0 - t)),
       prop_exp= wrap(function(t) if (t > y1) F1 * exp(k * (t - y1)) else F0 * exp(-k * (y0 - t))),
       accel_exp=wrap(function(t) if (t > y1) F1 - sum(Lf((y1 + 1):t)) else F0 + sum(Lf((t + 1):y0))),
       par=data.frame(linear_rate_km2_yr=r, prop_rate_pct_yr=-100 * k, accel_loss2025_km2_yr=Lf(2025),
                      accel_growth_pct_yr=100 * (exp(b) - 1), accel_b_p=summary(g)$coefficients[2, 4]))
}
res <- do.call(rbind, lapply(split(series, list(series$product, series$variant, series$unit), drop=TRUE), function(d) {
  f <- proj_fun(d); F25 <- d$forest_km2[d$year == 2025]; y0 <- min(d$year)
  out <- data.frame(product=d$product[1], variant=d$variant[1], unit=d$unit[1], extent_km2=d$extent_km2[1],
                    first_year=y0, forest_first_km2=d$forest_km2[1], forest2025_km2=F25,
                    forest2025_pct_extent=100 * F25 / d$extent_km2[1], loss_obs_pct=100 * (1 - F25 / d$forest_km2[1]), f$par)
  for (m in models) {
    out[[paste0("A1_", m)]]  <- 100 * (1 - F25 / f[[m]](1975))
    out[[paste0("A2a_", m)]] <- 100 * (1 - f[[m]](2075) / F25)
    out[[paste0("A2b_", m)]] <- 100 * (1 - f[[m]](2040) / f[[m]](1990))
  }
  out
}))
for (s in c("A1", "A2a", "A2b")) {
  res[[paste0(s, "_cat_lower")]] <- cat_of(res[[paste0(s, "_linear")]])
  res[[paste0(s, "_cat_upper")]] <- cat_of(pmax(res[[paste0(s, "_linear")]], res[[paste0(s, "_accel_exp")]]))
}
res <- res[order(res$product != "tmf", match(res$variant, names(variants)), match(res$unit, c(un, ALL))), ]
num <- sapply(res, is.numeric); res[num] <- lapply(res[num], function(x) round(x, 3))
write.csv(res, file.path(od, "critA_v03_results.csv"), row.names=FALSE)
print(res[res$variant == MAIN, c("product", "unit", "extent_km2", "forest2025_km2", "forest2025_pct_extent", "loss_obs_pct",
  "accel_growth_pct_yr", paste0(rep(c("A1_", "A2a_", "A2b_"), each=3), models))], row.names=FALSE)

## figure: trajectories and the three extrapolations, main variant, both products
d  <- series[series$variant == MAIN, ]
pj <- do.call(rbind, lapply(split(d, list(d$product, d$unit), drop=TRUE), function(s) {
  f <- proj_fun(s); t <- 1975:2075
  do.call(rbind, lapply(models, function(m) data.frame(product=s$product[1], unit=s$unit[1], year=t, model=m, f=f[[m]](t))))
}))
pj <- pj[!(pj$year > min(d$year[d$product == pj$product[1]]) & FALSE), ]
d$unit <- factor(d$unit, c(un, ALL), c(short, ALL)); pj$unit <- factor(pj$unit, c(un, ALL), c(short, ALL))
d$product <- prod_lab[d$product]; pj$product <- prod_lab[pj$product]
pj$model <- factor(pj$model, models, c("Linear (lower bound)", "Constant proportional rate", "Accelerating exponential (upper bound)"))
p <- ggplot() + annotate("rect", xmin=1975, xmax=2025, ymin=-Inf, ymax=Inf, fill="grey95") +
  geom_line(data=pj, aes(year, f / 1000, linetype=model, color=product), linewidth=0.45) +
  geom_point(data=d, aes(year, forest_km2 / 1000, color=product), size=0.8) +
  facet_wrap(~unit, ncol=2, scales="free_y") + expand_limits(y=0) +
  scale_color_manual(values=c("#1b7837", "#b35806"), name=NULL) +
  scale_linetype_manual(values=c("solid", "22", "dotted"), name=NULL) +
  scale_x_continuous(breaks=seq(1975, 2075, 25)) +
  labs(x=NULL, y="Forest area in potential peat extent ('000 km2)",
       title="Criterion A (v03 units): forest extent and extrapolations, TMF vs Hansen 30%",
       subtitle=sprintf("Potential extent = Crezee peat + 2 km buffer, terra firme > %.1f m removed. Observed values used inside each product's record.", cut_main),
       caption="A1 = 1975-2025; A2a = 2025-2075; A2b = 1990-2040. Accelerating exponential: annual loss = a*exp(b*t), fitted to observed annual losses. DRAFT.") +
  theme_minimal(base_size=10) + guides(color=guide_legend(nrow=2), linetype=guide_legend(nrow=3)) +
  theme(legend.position="bottom", plot.title=element_text(face="bold"), strip.text=element_text(face="bold"),
        plot.caption=element_text(hjust=0, size=7, color="grey35"), panel.grid.minor=element_blank())
ggsave(file.path(fd, "A_v03_trajectories_tmf_hansen.png"), p, width=10, height=8, dpi=250, bg="white")
cat("done\n")
