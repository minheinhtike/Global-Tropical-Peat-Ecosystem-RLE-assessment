## Criterion D (v03 units), final setup (10 Dec 2026), mirroring the agreed Criterion A bounds (critA_23):
##  Extent   moderate revised potential extent P = Crezee peat + 2 km buffer minus terra firme > 3.3 m, open water and natural
##           non-forest (critA_19b; removed-pixel forest / degradation from critA_27 subtracted zone by zone); Q = inside Crezee peat
##           (also minus the few removed pixels). Degradation up to 2025 counted in P; projected degradation after 2025 inside Q.
##  Indicator  s1 = share of remaining TMF forest (classes 1-2) degraded since 1990 (cumulative class 2, critD_06/07);
##             s2 = repeated degradation = s1 x unit share of degraded peat in TMF repeated subtypes 25-26 (~31-32%, critD_08).
##  Forms (on annual increases in the share, 2001-2025, 2024 increase replaced by the mean of 2023 and 2025):
##     lower = mean annual increase; central = rise to plateau (logistic, profile grid); upper = accelerating (exponential).
##     Sensitivity: upper fitted to 1991-2025 (as the previous upper bound), and the previous OLS linear fit 1990-2025.
##  Windows (percentage points of remaining forest):
##     D1  = sP(2025) - sP(1975);   D2a = sQ(2075) - sQ(2025);   D2b = [sP(2025) - sP(1990)] + [sQ(2040) - sQ(2025)].
##     sP is anchored at its observed 2000 value: before 2000 it is back-projected with each form (fitted to P), WITHOUT a floor at
##     zero, because TMF under-detects degradation before ~2000 and degradation missed then is not recorded later (the canopy
##     closes). The 1990-2000 observations are therefore not used. The series counts degradation since 1990, so its level is not an
##     absolute share before 2000: only differences are used, and the figure shows the share relative to 2025.
##  Severity scenarios: upper (any degradation 100%), graded (single 50%, repeated 100%), lower (repeated only 100%).
rle <- Sys.getenv("CONGO_RLE_DIR", ".")
od  <- file.path(rle, "Data/critD/v03"); fd <- file.path(rle, "Figures/critD"); oa <- file.path(rle, "Data/critA/v03")
yrs <- 1990:2025; CUT <- 3.3
units <- c("Predominantly Rain Fed (West)", "Predominantly Rain Fed (East)", "Predominantly River Fed (East)", "All three units")
zf <- readRDS(file.path(oa, "tmf_forest_by_unit_heightband_v03.rds")); zd <- readRDS(file.path(od, "tmf_degradation_by_unit_heightband_v03.rds"))
rm_ <- readRDS(file.path(oa, "removed_nnf_by_zone_v03.rds"))
sub_rm <- function(z, r, cols) { i <- match(z$zone, r$zone); for (cc in cols) z[[cc]] <- z[[cc]] - ifelse(is.na(i), 0, r[[cc]][i]); z }
zf <- sub_rm(zf, rm_$tmf, paste0("f", yrs)); zd <- sub_rm(zd, rm_$deg, paste0("d1_", yrs))
z  <- merge(zf, zd[, c("zone", paste0("d1_", yrs))], by="zone")
inP <- function(b) b == 0 | b == 102 | (b <= 100 & (b - 1) / 10 <= CUT + 1e-9)
sub <- read.csv(file.path(od, "tmf_subtypes_by_unit_v03.csv")); degc <- c(21:26, 54, 61, 62)
rep_share <- sapply(1:4, function(k) { d <- if (k == 4) sub else sub[sub$unit == k, ]; sum(d$km2[d$code %in% 25:26]) / sum(d$km2[d$code %in% degc]) })
ser <- do.call(rbind, lapply(c("P", "Q"), function(e) do.call(rbind, lapply(1:4, function(k) {
  d <- z[(k == 4 | z$unit == k) & (if (e == "P") inP(z$band) else z$band == 0), ]
  f <- colSums(d[paste0("f", yrs)]); d1 <- colSums(d[paste0("d1_", yrs)])
  data.frame(extent=e, unit=units[k], year=yrs, forest_km2=f, deg1_km2=d1, s1=100 * d1 / f, s2=100 * d1 / f * rep_share[k])
}))))
write.csv(ser, file.path(od, "critD_v03_final_series.csv"), row.names=FALSE)

fitL <- function(form, y, L) switch(form,
  lower = { m <- mean(L); function(t) rep(m, length(t)) },
  upper = , upper90 = { g <- suppressWarnings(glm(L ~ I(y - 2000), family=quasipoisson)); cf <- coef(g); function(t) exp(cf[1] + cf[2] * (t - 2000)) },
  central = { best <- c(Inf, NA, NA, NA)
    for (r in c(seq(0.02, 0.5, 0.02), 0.6, 0.8, 1, 1.5, 2)) for (t0 in seq(min(y) - 15, max(y) + 15, 0.5)) {
      g <- 1 / (1 + exp(-r * (y - t0))); K <- sum(L * g) / sum(g^2); e <- sum((L - K * g)^2)
      if (e < best[1]) best <- c(e, K, r, t0) }
    function(t) best[2] / (1 + exp(-best[3] * (t - best[4]))) })
forms <- c(lower="Lower: mean annual increase", central="Central: rise to plateau", upper="Upper: accelerating",
           upper90="Sensitivity: accelerating, 1991-2025 fit", lin="Sensitivity: linear OLS 1990-2025")
cl <- function(x) pmin(100, pmax(0, x))
curve_fn <- function(y, s, fm, a0=2000) {           # s(t), t in 1975:2075; observed from a0 to 2025, fitted outside (no floor before a0)
  if (fm == "lin") { m <- lm(s ~ y); b <- coef(m)[2]; g <- function(t) rep(b, length(t)) } else {
    ty <- y[-1]; L <- pmax(0, diff(s)); i <- which(ty == 2024); L[i] <- mean(L[c(i - 1, i + 1)])
    w <- if (fm == "upper90") ty > 1990 else ty > 2000; g <- fitL(fm, ty[w], L[w]) }
  sa <- s[y == a0]
  function(t) sapply(t, function(tt) if (tt >= a0 && tt <= max(y)) s[y == tt] else if (tt > max(y)) min(100, s[length(s)] + sum(g((max(y) + 1):tt))) else sa - sum(g((tt + 1):a0)))
}
grade <- function(e) { if (e[1] >= 80) return("CR"); if (e[1] >= 50 || e[2] >= 80) return("EN")
  if (e[1] >= 30 || e[2] >= 50 || e[3] >= 80) return("VU"); "LC" }
win <- data.frame(sub=c("D1", "D2a", "D2b"), t0=c(1975, 2025, 1990), t1=c(2025, 2075, 2040)); tt <- 1975:2075
res <- list(); cur <- list()
for (k in seq_along(units)) {
  P <- ser[ser$extent == "P" & ser$unit == units[k], ]; Q <- ser[ser$extent == "Q" & ser$unit == units[k], ]
  for (fm in names(forms)) {
    ch <- function(v) { fP <- curve_fn(P$year, P[[v]], fm); fQ <- curve_fn(Q$year, Q[[v]], fm, 1990)
      function(t) ifelse(t <= 2025, fP(t), fP(2025) + fQ(t) - fQ(2025)) }
    c1 <- ch("s1"); c2 <- ch("s2"); cur[[paste(k, fm)]] <- data.frame(unit=units[k], form=fm, year=tt, s1=c1(tt), s2=c2(tt))
    for (i in seq_len(nrow(win))) {
      e1 <- max(0, c1(win$t1[i]) - c1(win$t0[i])); e2 <- max(0, c2(win$t1[i]) - c2(win$t0[i]))
      res[[length(res) + 1]] <- data.frame(unit=units[k], form=forms[[fm]], window=win$sub[i], any_pp=round(e1, 2), repeated_pp=round(e2, 2),
        cat_upper=grade(c(e1, e1, e1)), cat_graded=grade(c(e2, e1, e1)), cat_lower=grade(c(e2, e2, e2)))
    }
  }
}
res <- do.call(rbind, res); cur <- do.call(rbind, cur)
write.csv(res, file.path(od, "critD_v03_final_results.csv"), row.names=FALSE)
s25 <- ser[ser$year %in% c(1990, 2025), c("extent", "unit", "year", "forest_km2", "s1", "s2")]
write.csv(s25, file.path(od, "critD_v03_final_observed_1990_2025.csv"), row.names=FALSE)
options(width=220); print(res, row.names=FALSE); print(s25, row.names=FALSE)

## figure: chained degraded share, one panel per unit; black = any degradation, red = repeated
bsty <- list(lower=list(lty=2, lwd=1.5), central=list(lty=1, lwd=2.2), upper=list(lty=3, lwd=1.8))
wcol <- c("#9c481d", "#4f55a0", "#176747")
for (ext in c("png", "pdf")) {
  fp <- file.path(fd, paste0("D_v03_final_degradation.", ext))
  if (ext == "png") png(fp, width=14, height=8.8, units="in", res=180) else pdf(fp, width=14, height=8.8)
  tryCatch({
    layout(matrix(c(1, 2, 5, 3, 4, 5), 2, byrow=TRUE), widths=c(1, 1, 0.55))
    par(mar=c(4.6, 4.8, 2.2, 1), oma=c(3.4, 0, 2.2, 0), mgp=c(3.2, 0.8, 0))
    for (k in seq_along(units)) {
      cu <- cur[cur$unit == units[k], ]; P <- ser[ser$extent == "P" & ser$unit == units[k], ]
      for (fm in unique(cu$form)) { j <- cu$form == fm; cu$s1[j] <- cu$s1[j] - cu$s1[j & cu$year == 2025]; cu$s2[j] <- cu$s2[j] - cu$s2[j & cu$year == 2025] }
      P$s1 <- P$s1 - P$s1[P$year == 2025]; P$s2 <- P$s2 - P$s2[P$year == 2025]
      lo <- min(cu$s1[cu$form %in% names(bsty)]); hi <- max(cu$s1[cu$form %in% names(bsty)], 3) * 1.08; rg <- hi - lo; yl <- c(lo - 0.45 * rg, hi)
      plot(NA, xlim=c(1975, 2077), ylim=yl, main=sub("Predominantly ", "", units[k]), xlab="Year",
           ylab="Degraded share relative to 2025 (pp of remaining forest)", yaxt="n")
      axis(2, at=pretty(c(lo, hi))); abline(h=0, col="grey80")
      rect(1990, lo, 2025, par("usr")[4], col="#f4f2eb", border=NA); abline(v=c(2000, 2025), col="grey60", lwd=.8, lty=c(3, 1))
      for (fm in names(bsty)) { x <- cu[cu$form == fm, ]
        lines(x$year, x$s1, lty=bsty[[fm]]$lty, lwd=bsty[[fm]]$lwd, col="black"); lines(x$year, x$s2, lty=bsty[[fm]]$lty, lwd=bsty[[fm]]$lwd * .8, col="#b2182b") }
      u <- P$year >= 2000; points(P$year[u], P$s1[u], pch=16, cex=.55, col="grey20"); points(P$year[u], P$s2[u], pch=17, cex=.5, col="#b2182b")
      points(P$year[!u], P$s1[!u], pch=1, cex=.55, col="grey55"); points(P$year[!u], P$s2[!u], pch=2, cex=.5, col="#e08a8a")
      r <- res[res$unit == units[k], ]; h <- diff(par("usr")[3:4])
      for (j in 1:3) {
        w <- win$sub[j]; yy <- par("usr")[3] + h * (0.03 + 0.115 * (3 - j))
        segments(win$t0[j], yy, win$t1[j], yy, col=wcol[j], lwd=2.5)
        segments(c(win$t0[j], win$t1[j]), yy - h * .012, y1=yy + h * .012, col=wcol[j], lwd=1.2)
        g <- function(f, v) r[[v]][r$window == w & r$form == forms[[f]]]
        lab <- sprintf("%s any: %.1f | %.1f | %.1f pp;  repeated: %.1f | %.1f | %.1f pp  [%s]", w, g("lower", "any_pp"), g("central", "any_pp"), g("upper", "any_pp"),
                       g("lower", "repeated_pp"), g("central", "repeated_pp"), g("upper", "repeated_pp"),
                       paste(unique(c(g("lower", "cat_graded"), g("central", "cat_graded"), g("upper", "cat_graded"))), collapse="-"))
        text(if (w == "D2a") 2076 else win$t0[j], yy + h * .014, lab, adj=c(if (w == "D2a") 1 else 0, 0), cex=0.72, col=wcol[j], font=2)
      }
      box()
    }
    par(mar=c(0, 0, 0, 0)); plot.new()
    legend("center", bty="n", cex=1, y.intersp=1.3,
           legend=c("Degraded (observed, used)", "Repeatedly degraded (estimated, ~32%)", forms[names(bsty)],
                    "Open symbols: 1990-1999, under-detected, not used", "Observation period 1990-2025", "D1: 1975-2025", "D2a: 2025-2075", "D2b: 1990-2040",
                    "Labels: lower | central | upper (pp)", "[graded-severity category]"),
           pch=c(16, 17, NA, NA, NA, 1, 15, NA, NA, NA, NA, NA), pt.cex=c(1, 1, NA, NA, NA, NA, 2.6, NA, NA, NA, NA, NA),
           lty=c(NA, NA, 2, 1, 3, NA, NA, 1, 1, 1, NA, NA), lwd=c(NA, NA, 1.5, 2.2, 1.8, NA, NA, 3, 3, 3, NA, NA),
           col=c("grey20", "#b2182b", "black", "black", "black", "grey20", "#f4f2eb", wcol, "grey20", "grey20"))
    mtext("Criterion D, v03 units: forest degradation (JRC TMF v1_2025). To 2025 in the revised potential extent; after 2025 inside Crezee peat",
          3, outer=TRUE, cex=1, font=2, line=0.6)
    mtext(paste("Share of remaining forest degraded since 1990. All bounds fitted to annual increases in the share 2001-2025, 2024 replaced by the mean of 2023 and 2025;",
                "before 2000 back-projected in the potential extent\n(1990s observations under-detected, not used). After 2025: projected increase inside Crezee peat. Black = any degradation, red = repeated.",
                "Revised potential extent = Crezee peat + 2 km buffer minus terra firme > 3.3 m, open water and natural non-forest. DRAFT."),
          1, outer=TRUE, cex=.72, line=2.2)
  }, finally=dev.off())
}
cat("done\n")
