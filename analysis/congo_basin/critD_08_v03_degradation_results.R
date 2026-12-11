## Criterion D (v03 units), revised after the workshop to mirror Criterion A:
##  Indicator  share of remaining forest (TMF classes 1-2) in the potential peat extent that has been degraded
##             s1 = degraded since 1990 (TMF annual class 2, cumulative)                                   [critD_06/07]
##             s2 = repeated degradation = s1 x share of degraded peat in TMF repeated-degradation subtypes (25-26)
##                  by unit (TransitionMap_Subtypes on Crezee peat; ~31-32% in every unit). The annual layer cannot be used
##                  for repeats because a degraded pixel stays class 2 until it is deforested, so a second episode is invisible.
##  Severity scenarios (relative severity of a degraded pixel vs undisturbed forest; sensitivity analysis):
##     upper   any degradation = 100%            -> extent >= 80/50/30% severity = s1
##     graded  single episode = 50%, repeated = 100% -> extent >= 80% = s2;  >= 50% and >= 30% = s1
##     lower   repeated degradation only = 100%  -> extent at all levels = s2
##  Extrapolation, as for A: linear (OLS on 1990-2025, lower bound) and accelerating (annual increase in the share fitted
##     as a*exp(b*t), quasi-Poisson; upper bound) fitted to 1990-2025, and again to 2000-2025 only (1990s degradation is
##     under-detected for lack of Landsat images, which inflates the fitted acceleration); observed values inside 1990-2025.
##  Windows D1 = 1975-2025, D2a = 2025-2075, D2b = 1990-2040: extent = increase in the share over the window (percentage
##     points of remaining forest). Graded with the D thresholds (CR 80/80; EN 80/50 or 50/80; VU 80/30, 50/50 or 30/80).
##  Sensitivity also over the potential-extent definitions used for A.
suppressPackageStartupMessages(library(terra))
rle <- Sys.getenv("CONGO_RLE_DIR", ".")
od  <- file.path(rle, "Data/critD/v03"); fd <- file.path(rle, "Figures/critD")
zf  <- readRDS(file.path(rle, "Data/critA/v03/tmf_forest_by_unit_heightband_v03.rds"))
zd  <- readRDS(file.path(od, "tmf_degradation_by_unit_heightband_v03.rds"))
z   <- merge(zf, zd[, !(names(zd) %in% c("unit", "band"))], by="zone")
yrs <- 1990:2025
units <- c("Predominantly Rain Fed (West)", "Predominantly Rain Fed (East)", "Predominantly River Fed (East)", "All three units")
keep <- function(band, cut) band == 0 | (band == 102 & cut > -Inf) | (band <= 100 & (band - 1) / 10 <= cut + 1e-9) | (band == 101 & is.infinite(cut) & cut > 0)
variants <- c("Crezee peat only (no buffer)"=-Inf, "2 km buffer, terra firme > 2 m removed"=2, "2 km buffer, terra firme > 3.3 m removed (main)"=3.3,
              "2 km buffer, terra firme > 5 m removed"=5, "2 km buffer, no terra firme removal"=Inf)
MAIN <- names(variants)[3]
ser <- do.call(rbind, lapply(names(variants), function(v) do.call(rbind, lapply(1:4, function(k) {
  d <- z[(k == 4 | z$unit == k) & keep(z$band, variants[[v]]), ]
  f <- colSums(d[paste0("f", yrs)]); d1 <- colSums(d[paste0("d1_", yrs)]); d2 <- colSums(d[paste0("d2_", yrs)])
  data.frame(variant=v, unit=units[k], year=yrs, forest_km2=f, deg1_km2=d1, deg2_km2=d2, s1=100 * d1 / f, s2=100 * d2 / f)
}))))
sub <- read.csv(file.path(od, "tmf_subtypes_by_unit_v03.csv")); degc <- c(21:26, 54, 61, 62)
rep_share <- sapply(1:4, function(k) { d <- if (k == 4) sub else sub[sub$unit == k, ]; sum(d$km2[d$code %in% 25:26]) / sum(d$km2[d$code %in% degc]) })
ser$s2 <- ser$s1 * rep_share[match(ser$unit, units)]; ser$deg2_km2 <- ser$deg1_km2 * rep_share[match(ser$unit, units)]
write.csv(ser, file.path(od, "critD_v03_degradation_series.csv"), row.names=FALSE)

proj <- function(y, s, from=1990) {                        # linear (OLS) and accelerating functions of t, clamped 0-100
  m <- lm(s ~ y); inc <- pmax(0, diff(s)); ty <- y[-1] - 2000; w <- y[-1] > from
  g <- suppressWarnings(glm(inc[w] ~ ty[w], family=quasipoisson)); a <- coef(g)
  Lf <- function(t) exp(a[1] + a[2] * (t - 2000))
  cl <- function(x) pmin(100, pmax(0, x))
  list(lin=function(t) cl(predict(m, data.frame(y=t))),
       acc=function(t) cl(sapply(t, function(tt) if (tt %in% y) s[y == tt] else if (tt > max(y)) s[length(s)] + sum(Lf((max(y) + 1):tt)) else s[1] - sum(Lf((tt + 1):min(y))))),
       growth=100 * (exp(a[2]) - 1), ols=coef(m)[2])
}
win <- data.frame(sub=c("D1", "D2a", "D2b"), t0=c(1975, 2025, 1990), t1=c(2025, 2075, 2040))
lim <- c(80, 50, 30)
grade <- function(e) { if (e[1] >= 80) return("CR"); if (e[1] >= 50 || e[2] >= 80) return("EN")
  if (e[1] >= 30 || e[2] >= 50 || e[3] >= 80) return("VU"); "LC" }
res <- do.call(rbind, lapply(split(ser, list(ser$variant, ser$unit), drop=TRUE), function(d) {
  P1 <- list(lin=proj(d$year, d$s1), acc=proj(d$year, d$s1), acc00=proj(d$year, d$s1, 2000))
  P2 <- list(lin=proj(d$year, d$s2), acc=proj(d$year, d$s2), acc00=proj(d$year, d$s2, 2000))
  do.call(rbind, lapply(c("lin", "acc", "acc00"), function(fm) do.call(rbind, lapply(seq_len(nrow(win)), function(i) {
    f1 <- P1[[fm]][[if (fm == "lin") "lin" else "acc"]]; f2 <- P2[[fm]][[if (fm == "lin") "lin" else "acc"]]
    p1 <- P1[[fm]]; p2 <- P2[[fm]]
    e1 <- max(0, f1(win$t1[i]) - f1(win$t0[i])); e2 <- max(0, f2(win$t1[i]) - f2(win$t0[i]))
    sc <- list(upper=c(e1, e1, e1), graded=c(e2, e1, e1), lower=c(e2, e2, e2))
    data.frame(variant=d$variant[1], unit=d$unit[1], form=c(lin="linear", acc="accelerating", acc00="accelerating (2000-2025 fit)")[fm], window=win$sub[i],
               any_degr_pp=round(e1, 2), repeated_pp=round(e2, 2),
               s1_2025=round(d$s1[d$year == 2025], 2), s2_2025=round(d$s2[d$year == 2025], 2),
               growth_s1_pct_yr=round(p1$growth, 2), growth_s2_pct_yr=round(p2$growth, 2),
               cat_upper=grade(sc$upper), cat_graded=grade(sc$graded), cat_lower=grade(sc$lower))
  }))))
}))
res <- res[order(match(res$variant, names(variants)), match(res$unit, units), match(res$form, c("linear", "accelerating", "accelerating (2000-2025 fit)")), match(res$window, win$sub)), ]
write.csv(res, file.path(od, "critD_v03_results.csv"), row.names=FALSE)
print(res[res$variant == MAIN, -1], row.names=FALSE)

## figure in the style of the A figure: observed shares, linear and accelerating extrapolations, window labels
s  <- ser[ser$variant == MAIN, ]; grid <- 1975:2075
inks <- c("#13766d", "#b25236", "#864589", "#6b7024"); wcol <- c("#9c481d", "#4f55a0", "#176747")
for (ext in c("png", "pdf")) {
  fp <- file.path(fd, paste0("D_v03_degradation_extrapolation.", ext))
  if (ext == "png") png(fp, width=14, height=8.6, units="in", res=180) else pdf(fp, width=14, height=8.6)
  tryCatch({
    layout(matrix(c(1, 2, 5, 3, 4, 5), 2, byrow=TRUE), widths=c(1, 1, 0.55))
    par(mar=c(4.6, 4.8, 2.2, 1), oma=c(2.2, 0, 2.2, 0), mgp=c(3.2, 0.8, 0))
    for (k in seq_along(units)) {
      d <- s[s$unit == units[k], ]; p1 <- proj(d$year, d$s1); p2 <- proj(d$year, d$s2)
      p3 <- proj(d$year, d$s1, 2000)
      cur <- cbind(p1$lin(grid), p1$acc(grid), p2$lin(grid), p2$acc(grid), p3$acc(grid))
      hi <- max(cur, d$s1); yl <- c(-0.45 * hi, hi)
      plot(grid, cur[, 1], type="n", ylim=yl, xlim=c(1975, 2077), main=sub("Predominantly ", "", units[k]), xlab="Year",
           ylab="Share of remaining forest degraded (%)", yaxt="n")
      axis(2, at=pretty(c(0, hi))); abline(h=0, col="grey80")
      rect(1990, 0, 2025, par("usr")[4], col="#f4f2eb", border=NA)
      lines(grid, cur[, 1], lty=2); lines(grid, cur[, 2], lty=3, lwd=1.6); lines(grid, cur[, 5], lty=4, lwd=1.2, col="grey35")
      lines(grid, cur[, 3], lty=2, col="#b2182b"); lines(grid, cur[, 4], lty=3, lwd=1.6, col="#b2182b")
      points(d$year, d$s1, pch=16, cex=.5, col=inks[k]); points(d$year, d$s2, pch=17, cex=.5, col="#b2182b")
      r <- res[res$variant == MAIN & res$unit == units[k], ]; h <- diff(par("usr")[3:4])
      for (j in 1:3) {
        yy <- par("usr")[3] + h * (0.03 + 0.12 * (3 - j)); w <- win$sub[j]
        segments(win$t0[j], yy, win$t1[j], yy, col=wcol[j], lwd=2)
        segments(c(win$t0[j], win$t1[j]), yy - h * .012, y1=yy + h * .012, col=wcol[j], lwd=1.2)
        a <- r[r$window == w & r$form == "linear", ]; b <- r[r$window == w & r$form == "accelerating", ]; c0 <- r[r$window == w & r$form == "accelerating (2000-2025 fit)", ]
        text((win$t0[j] + win$t1[j]) / 2, yy, sprintf("%s  any: lin %.1f | acc %.1f / %.1f pp", w, a$any_degr_pp, c0$any_degr_pp, b$any_degr_pp),
             pos=3, offset=0.3, cex=0.85, col=wcol[j], font=2)
      }
      box()
    }
    par(mar=c(0, 0, 0, 0)); plot.new()
    legend("center", bty="n", cex=1.05, y.intersp=1.3,
           legend=c("Degraded since 1990 (observed)", "Repeatedly degraded (estimated, ~32% of degraded)", "Linear fit, extended (lower bound)",
                    "Accelerating increase, fit 1990-2025 (upper bound)", "Accelerating increase, fit 2000-2025", "Observation period 1990-2025", "D1: 1975-2025", "D2a: 2025-2075", "D2b: 1990-2040",
                    "", "Window labels: increase in degraded share (pp):", "linear | accelerating 2000-fit / 1990-fit"),
           pch=c(16, 17, NA, NA, NA, 15, NA, NA, NA, NA, NA, NA), pt.cex=c(1, 1, NA, NA, NA, 2.6, rep(NA, 6)),
           lty=c(NA, NA, 2, 3, 4, NA, 1, 1, 1, NA, NA, NA), lwd=c(NA, NA, 1.2, 1.6, 1.2, NA, 3, 3, 3, NA, NA, NA),
           col=c("grey30", "#b2182b", "black", "black", "grey35", "#f4f2eb", wcol, NA, NA, NA))
    mtext("Criterion D, v03 units: forest degradation in the potential peat forest extent (JRC TMF v1_2025), observed 1990-2025 and extrapolated",
          3, outer=TRUE, cex=1, font=2, line=0.6)
    mtext("Black = degraded at least once; red = repeated degradation. Share of forest remaining in each year, Crezee peat + 2 km buffer minus terra firme > 3.3 m. DRAFT.",
          1, outer=TRUE, cex=.75, line=0.8)
  }, finally=dev.off())
}
cat("done\n")
