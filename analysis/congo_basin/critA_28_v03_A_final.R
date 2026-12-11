## Criterion A (v03 units), FINAL (10 Dec 2026; supersedes critA_23, same outputs). Changes from critA_23:
##  (a) all series rebuilt on the moderate revised potential extent: forest in removed open-water / natural non-forest pixels
##      (critA_27) subtracted zone by zone from the critA_08 tables, for P and for Q (Crezee peat);
##  (b) A1 back-projection for TMF anchored at 2000 (as Hansen), not 1990: TMF loss before ~2000 is poorly detected, so the
##      1990-2000 observed series is replaced by each fitted form. A2b keeps the observed TMF 1990 forest: missed 1990s clearings
##      stay visible as non-forest and are recorded later inside the record, so the 1990-2025 total is retained.
## Previous header:
## Criterion A (v03 units): A1, A2a and A2b in one place, agreed bounds (9 Dec 2026). A1 = 1 - P(2025)/P(1975), with the
## pre-record years (TMF before 1990, Hansen before 2000) back-projected with each bound fitted to annual losses in the potential
## extent 2001-2025 (2024 replaced as below) and P(1975) capped at the moderate revised potential extent (critA_19b/20: potential
## extent minus open water and natural non-forest). Note for A1 the accelerating form gives the LEAST past loss.
## A2 as below. Loss to 2025 counted in the potential extent; loss after 2025 projected
## and counted inside Crezee peat only:  A2a = 1 - Q(2075)/Q(2025);  A2b = 1 - [P(2025)/P(1990)] x [Q(2040)/Q(2025)]
## (P = forest in potential extent, Q = forest inside Crezee peat; Hansen P(1990) by OLS hindcast).
## All bounds fitted to annual losses inside Crezee peat, 2001-2025, with the 2024 loss (drought-fire pulse) replaced by the
## mean of 2023 and 2025:
##   lower    constant annual loss = mean 2001-2025
##   central  logistic (annual loss rising to a plateau), least squares by profile grid       (best in hindcast, critA_18/21)
##   upper    accelerating exponential, quasi-Poisson                                          (stress test)
##   SSPs     Chen et al. (2022) relative forest change inside Crezee peat, 8 SSP-RCPs
## Products: JRC TMF v1_2025 (main) and Hansen GFC v1.13 >= 30% (sensitivity).
rle <- Sys.getenv("CONGO_RLE_DIR", ".")
od  <- file.path(rle, "Data/critA/v03"); fd <- file.path(rle, "Figures/critA")
units <- c("Predominantly Rain Fed (West)", "Predominantly Rain Fed (East)", "Predominantly River Fed (East)", "All three units")
mx  <- read.csv(file.path(od, "natural_nonforest_extent_A1_check_v2.csv")); capx <- setNames(mx$extent_moderate, mx$unit)
QV  <- "Crezee peat only (no buffer)"; PV <- "Revised potential extent (main)"
rmz <- readRDS(file.path(od, "removed_nnf_by_zone_v03.rds"))
inP <- function(b) b == 0 | b == 102 | (b <= 100 & (b - 1) / 10 <= 3.3 + 1e-9)
s0  <- do.call(rbind, lapply(c("tmf", "hansen30"), function(p) {
  yy <- if (p == "tmf") 1990:2025 else 2000:2025; fc <- paste0("f", yy)
  z <- readRDS(file.path(od, sprintf("%s_forest_by_unit_heightband_v03.rds", p))); r <- rmz[[p]]; i <- match(z$zone, r$zone)
  for (cc in fc) z[[cc]] <- z[[cc]] - ifelse(is.na(i), 0, r[[cc]][i])
  do.call(rbind, lapply(c(PV, QV), function(v) do.call(rbind, lapply(1:4, function(k) {
    d <- z[(k == 4 | z$unit == k) & (if (v == PV) inP(z$band) else z$band == 0), ]
    data.frame(product=p, variant=v, unit=units[k], year=yy, forest_km2=colSums(d[fc])) }))))
}))
write.csv(s0, file.path(od, "critA_v03_forest_series_revised.csv"), row.names=FALSE)
ch  <- read.csv(file.path(od, "chen_ssp_forest_by_unit_v03.csv")); ch <- ch[ch$what == "peat" & ch$scenario != "baseline", ]
units <- c("Predominantly Rain Fed (West)", "Predominantly Rain Fed (East)", "Predominantly River Fed (East)", "All three units")
inks  <- c("#13766d", "#b25236", "#864589", "#6b7024")
scen  <- sort(unique(ch$scenario)); scol <- setNames(hcl.colors(length(scen), "Dark 3"), scen)
slab  <- setNames(sub("SSP(\\d)_RCP(\\d)(\\d)", "SSP\\1-\\2.\\3", scen), scen)
prod_lab <- c(tmf="JRC TMF v1_2025 (main)", hansen30="Hansen GFC v1.13, tree cover >= 30% (sensitivity)")
bounds <- c(lower="Lower: mean annual loss", central="Central: rise to plateau", upper="Upper: accelerating (stress test)")
bsty <- list(lower=list(lty=2, lwd=1.5, col="black"), central=list(lty=1, lwd=2.2, col="black"), upper=list(lty=3, lwd=1.8, col="#b2182b"))
cat_of <- function(x) ifelse(x >= 80, "CR", ifelse(x >= 50, "EN", ifelse(x >= 30, "VU", "LC")))

fitL <- function(form, y, L) switch(form,
  lower = { m <- mean(L); function(t) rep(m, length(t)) },
  upper = { g <- suppressWarnings(glm(L ~ I(y - 2000), family=quasipoisson)); cf <- coef(g); function(t) exp(cf[1] + cf[2] * (t - 2000)) },
  central = { best <- c(Inf, NA, NA, NA)
    for (r in c(seq(0.02, 0.5, 0.02), 0.6, 0.8, 1, 1.5, 2)) for (t0 in seq(min(y) - 15, max(y) + 15, 0.5)) {
      g <- 1 / (1 + exp(-r * (y - t0))); K <- sum(L * g) / sum(g^2); e <- sum((L - K * g)^2)
      if (e < best[1]) best <- c(e, K, r, t0) }
    function(t) best[2] / (1 + exp(-best[3] * (t - best[4]))) })
chen_rel <- function(k) {
  d <- if (k == 4) aggregate(forest_km2 ~ scenario + year, ch, sum) else ch[ch$unit == k, ]
  lapply(setNames(scen, scen), function(sc) { x <- d[d$scenario == sc, ]; x <- x[order(x$year), ]
    f <- approxfun(x$year, x$forest_km2); function(t) f(t) / f(2025) })
}

rows <- list(); fits <- list()
for (p in names(prod_lab)) for (k in seq_along(units)) {
  Q <- s0[s0$product == p & s0$variant == QV & s0$unit == units[k], ]; Q <- Q[order(Q$year), ]
  P <- s0[s0$product == p & s0$variant == PV & s0$unit == units[k], ]; P <- P[order(P$year), ]
  y <- Q$year[-1]; L <- pmax(0, -diff(Q$forest_km2)); i <- which(y == 2024); L[i] <- mean(L[c(i - 1, i + 1)])
  w <- y > 2000; Q25 <- Q$forest_km2[Q$year == 2025]; P25 <- P$forest_km2[P$year == 2025]
  P1990 <- if (1990 %in% P$year) P$forest_km2[P$year == 1990] else predict(lm(forest_km2 ~ year, P), data.frame(year=1990))
  yp <- P$year[-1]; Lp <- pmax(0, -diff(P$forest_km2)); ip <- which(yp == 2024); Lp[ip] <- mean(Lp[c(ip - 1, ip + 1)]); wp <- yp > 2000
  y0 <- 2000; F0 <- P$forest_km2[P$year == 2000]                    # anchor both products at 2000
  t5 <- 2025:2075; idx <- list(); dec <- list(); back <- list()
  for (b in names(bounds)) {
    g <- fitL(b, y[w], L[w]); q <- 100 * pmax(0, Q25 - cumsum(c(0, g(2026:2075)))) / Q25; idx[[b]] <- q
    gp <- fitL(b, yp[wp], Lp[wp]); tb <- 1975:y0
    Fb <- sapply(tb, function(t) if (t == y0) F0 else F0 + sum(gp((t + 1):y0))); Fb <- pmin(Fb, capx[[units[k]]])
    back[[b]] <- data.frame(year=tb, idx=100 * Fb / P25)
    P1990b <- if (1990 %in% P$year) P$forest_km2[P$year == 1990] else Fb[tb == 1990]
    dec[[b]] <- data.frame(product=p, unit=units[k], form=bounds[[b]], A1=100 * (1 - P25 / Fb[1]), A1_capped=Fb[1] >= capx[[units[k]]] - 1e-6,
                           A2a=100 - q[t5 == 2075], A2b=100 * (1 - (P25 / P1990b) * q[t5 == 2040] / 100),
                           loss2026_km2=g(2026), loss2050_km2=g(2050))
  }
  rel <- chen_rel(k); ssp <- sapply(rel, function(r) 100 * r(t5))
  P1990c <- if (1990 %in% P$year) P$forest_km2[P$year == 1990] else back$lower$idx[back$lower$year == 1990] * P25 / 100
  for (sc in scen) dec[[sc]] <- data.frame(product=p, unit=units[k], form=paste("Chen", slab[[sc]]), A1=NA, A1_capped=NA, A2a=100 * (1 - rel[[sc]](2075)),
                                           A2b=100 * (1 - (P25 / P1990c) * rel[[sc]](2040)), loss2026_km2=NA, loss2050_km2=NA)
  rows[[length(rows) + 1]] <- do.call(rbind, dec)
  fits[[paste(p, k)]] <- list(P=P, Q=Q, P25=P25, Q25=Q25, idx=idx, back=back, ssp=ssp, dec=do.call(rbind, dec), L=L, y=y)
}
out <- do.call(rbind, rows); out$A1_cat <- cat_of(out$A1); out$A2a_cat <- cat_of(out$A2a); out$A2b_cat <- cat_of(out$A2b)
num <- sapply(out, is.numeric); out[num] <- lapply(out[num], round, 2)
write.csv(out, file.path(od, "critA_v03_A_all_final.csv"), row.names=FALSE)
## compact summary: bounds + SSP range
sm <- do.call(rbind, lapply(split(out, list(out$product, out$unit), drop=TRUE), function(d) {
  s <- d[grepl("^Chen", d$form), ]; b <- d[!grepl("^Chen", d$form), ]
  data.frame(product=d$product[1], unit=d$unit[1], A1_lower=b$A1[1], A1_central=b$A1[2], A1_upper=b$A1[3],
             A2a_lower=b$A2a[1], A2a_central=b$A2a[2], A2a_upper=b$A2a[3], A2a_SSP=sprintf("%.1f to %.1f", min(s$A2a), max(s$A2a)),
             A2b_lower=b$A2b[1], A2b_central=b$A2b[2], A2b_upper=b$A2b[3], A2b_SSP=sprintf("%.1f to %.1f", min(s$A2b), max(s$A2b)),
             cat_A1=paste(unique(cat_of(range(b$A1))), collapse="-"), cat_A2a=paste(unique(cat_of(b$A2a[c(1, 3)])), collapse="-"), cat_A2b=paste(unique(cat_of(b$A2b[c(1, 3)])), collapse="-"))
}))
sm <- sm[order(sm$product != "tmf", match(sm$unit, units)), ]
write.csv(sm, file.path(od, "critA_v03_A_all_final_summary.csv"), row.names=FALSE)
options(width=200); print(sm, row.names=FALSE)

## figures, one per product: forest index (2025 = 100); potential extent observed to 2025, inside Crezee peat after
for (p in names(prod_lab)) for (ext in c("png", "pdf")) {
  fp <- file.path(fd, sprintf("A_v03_all_final_%s.%s", p, ext))
  if (ext == "png") png(fp, width=14, height=8.8, units="in", res=180) else pdf(fp, width=14, height=8.8)
  tryCatch({
    layout(matrix(c(1, 2, 5, 3, 4, 5), 2, byrow=TRUE), widths=c(1, 1, 0.62))
    par(mar=c(4.6, 4.8, 2.2, 1), oma=c(3.6, 0, 2.2, 0), mgp=c(3.2, 0.8, 0))
    for (k in seq_along(units)) {
      x <- fits[[paste(p, k)]]; t5 <- 2025:2075
      obsP <- 100 * x$P$forest_km2 / x$P25; obsQ <- 100 * x$Q$forest_km2 / x$Q25
      vals <- c(obsP, unlist(x$idx[c("lower", "central")]), x$ssp, unlist(lapply(x$back, `[[`, "idx"))); hi <- max(vals, 100); lo <- max(40, min(vals, x$idx$upper))
      yl <- c(lo - 0.45 * (hi - lo), hi + 0.02 * (hi - lo))
      plot(NA, xlim=c(1975, 2077), ylim=yl, main=sub("Predominantly ", "", units[k]), xlab="Year",
           ylab="Forest relative to 2025 (%)", yaxt="n")
      axis(2, at=pretty(c(lo, hi)))
      rect(min(x$P$year), par("usr")[3], 2025, par("usr")[4], col="#f4f2eb", border=NA); abline(v=2025, col="grey60", lwd=.8)
      for (sc in scen) lines(t5, x$ssp[, sc], col=scol[sc], lwd=1)
      for (b in names(bounds)) { lines(t5, x$idx[[b]], lty=bsty[[b]]$lty, lwd=bsty[[b]]$lwd, col=bsty[[b]]$col)
        lines(x$back[[b]]$year, x$back[[b]]$idx, lty=bsty[[b]]$lty, lwd=bsty[[b]]$lwd, col=bsty[[b]]$col) }
      abline(h=100 * capx[[units[k]]] / x$P25, col="grey50", lty=4, lwd=.8)
      points(x$Q$year, obsQ, pch=1, cex=.4, col="grey55"); points(x$P$year, obsP, pch=16, cex=.5, col=inks[k])
      h <- diff(par("usr")[3:4]); d <- x$dec; s <- d[grepl("^Chen", d$form), ]
      for (j in 1:3) {
        w <- c("A1", "A2a", "A2b")[j]; t0 <- c(1975, 2025, 1990)[j]; t1 <- c(2025, 2075, 2040)[j]; col <- c("#9c481d", "#4f55a0", "#176747")[j]
        yy <- par("usr")[3] + h * (0.035 + 0.12 * (3 - j))
        segments(max(t0, par("usr")[1]), yy, t1, yy, col=col, lwd=2)
        segments(c(max(t0, par("usr")[1]), t1), yy - h * .012, y1=yy + h * .012, col=col, lwd=1.2)
        v <- d[[w]]; lab <- if (w == "A1") sprintf("A1  lower %.1f | central %.1f | upper %.1f%%", v[1], v[2], v[3]) else
          sprintf("%s  lower %.1f | central %.1f | upper %.1f | SSPs %.1f to %.1f%%", w, v[1], v[2], v[3], min(s[[w]]), max(s[[w]]))
        if (w == "A1") text(2000, yy, lab, pos=3, offset=0.3, cex=0.78, col=col, font=2) else text(2076, yy + h * .015, lab, adj=c(1, 0), cex=0.78, col=col, font=2)
      }
      box()
    }
    par(mar=c(0, 0, 0, 0)); plot.new()
    legend("center", bty="n", cex=1, y.intersp=1.25,
           legend=c("Observed, potential extent", "Observed, inside Crezee peat", bounds, "Revised potential extent (1975 cap)", "Observation period",
                    paste("Chen et al. 2022:", slab[scen]), "A1: 1975-2025", "A2a: 2025-2075", "A2b: 1990-2040"),
           pch=c(16, 1, NA, NA, NA, NA, 15, rep(NA, length(scen) + 3)), pt.cex=c(1, 1, NA, NA, NA, NA, 2.6, rep(NA, length(scen) + 3)),
           lty=c(NA, NA, 2, 1, 3, 4, NA, rep(1, length(scen)), 1, 1, 1), lwd=c(NA, NA, 1.5, 2.2, 1.8, .8, NA, rep(1.4, length(scen)), 3, 3, 3),
           col=c("grey30", "grey55", "black", "black", "#b2182b", "grey50", "#f4f2eb", scol[scen], "#9c481d", "#4f55a0", "#176747"))
    mtext(sprintf("Criterion A, v03 units: %s. To 2025 in the potential extent (back-projected before 2000); after 2025 inside Crezee peat", prod_lab[p]),
          3, outer=TRUE, cex=1, font=2, line=0.6)
    mtext(paste("All bounds fitted to annual forest loss 2001-2025 (potential extent for back-projection, Crezee peat for projection), 2024 drought-fire pulse replaced by the mean of 2023 and 2025.\n",
                "Index = forest / 2025 forest. Before 2000 (both products) back-projected; TMF 1990s observations shown but not used for A1. 1975 forest capped at the revised potential extent (minus open water and natural non-forest).\nA2b = 1 - [P2025/P1990] x [Q2040/Q2025] (P = potential extent, Q = inside Crezee peat).",
                "SSPs: Chen et al. (2022) forest change inside Crezee peat. DRAFT."), 1, outer=TRUE, cex=.72, line=2.6)
  }, finally=dev.off())
}
cat("done\n")
