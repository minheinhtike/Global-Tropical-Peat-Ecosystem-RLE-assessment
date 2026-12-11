## A2 bounds with a common fitting window: lower = mean annual loss, central = logistic (rise to plateau), upper = accelerating
## exponential, each fitted to (a) years after 2000 or (b) the last 10 years. Inside Crezee peat; 2024 loss replaced by the mean
## of 2023 and 2025 for fitting. Hindcast skill (origins 2011/2013/2015, 8-yr horizon) and A2a/A2b for each window.
rle <- Sys.getenv("CONGO_RLE_DIR", "."); od <- file.path(rle, "Data/critA/v03")
s0 <- read.csv(file.path(od, "critA_v03_forest_series.csv")); QV <- "Crezee peat only (no buffer)"; PV <- grep("\\(main\\)", unique(s0$variant), value=TRUE)
units <- c("Predominantly Rain Fed (West)", "Predominantly Rain Fed (East)", "Predominantly River Fed (East)", "All three units")
cat_of <- function(x) ifelse(x >= 80, "CR", ifelse(x >= 50, "EN", ifelse(x >= 30, "VU", "LC")))
fitL <- function(form, y, L) {            # y, L: years and annual losses in the fitting window
  switch(form,
   mean = { m <- mean(L); function(t) rep(m, length(t)) },
   accel = { g <- suppressWarnings(glm(L ~ I(y - 2000), family=quasipoisson)); cf <- coef(g); function(t) exp(cf[1] + cf[2] * (t - 2000)) },
   logistic = {   # least squares by profile grid: for each (r, t0), the plateau K is linear; t0 within the window +/- 15 yr
     best <- c(Inf, NA, NA, NA)
     for (r in c(seq(0.02, 0.5, 0.02), 0.6, 0.8, 1, 1.5, 2)) for (t0 in seq(min(y) - 15, max(y) + 15, 0.5)) {
       g <- 1 / (1 + exp(-r * (y - t0))); K <- sum(L * g) / sum(g^2); e <- sum((L - K * g)^2)
       if (e < best[1]) best <- c(e, K, r, t0) }
     function(t) best[2] / (1 + exp(-best[3] * (t - best[4]))) })
}
win <- function(w, y, last) if (w == "since 2000") y > 2000 & y <= last else y > last - 10 & y <= last
hc <- list(); pj <- list()
for (p in c("tmf", "hansen30")) for (k in units) {
  Q <- s0[s0$product == p & s0$variant == QV & s0$unit == k, ]; Q <- Q[order(Q$year), ]
  P <- s0[s0$product == p & s0$variant == PV & s0$unit == k, ]; P <- P[order(P$year), ]
  y <- Q$year[-1]; L <- pmax(0, -diff(Q$forest_km2)); i <- which(y == 2024); L[i] <- mean(L[c(i - 1, i + 1)])
  for (w in c("since 2000", "last 10 years")) for (f in c("mean", "logistic", "accel")) {
    for (o in c(2011, 2013, 2015)) { s <- win(w, y, o); te <- (o + 1):(o + 8)
      pr <- sum(fitL(f, y[s], L[s])(te)); ob <- sum(L[y %in% te])
      hc[[length(hc) + 1]] <- data.frame(product=p, unit=k, window=w, form=f, origin=o, ratio=pr / ob) }
    s <- win(w, y, 2025); g <- fitL(f, y[s], L[s]); Q25 <- Q$forest_km2[Q$year == 2025]; P25 <- P$forest_km2[P$year == 2025]
    P1990 <- if (1990 %in% P$year) P$forest_km2[P$year == 1990] else predict(lm(forest_km2 ~ year, P), data.frame(year=1990))
    q <- function(t) max(0, Q25 - sum(g(2026:t)))
    a2a <- 100 * (1 - q(2075) / Q25); a2b <- 100 * (1 - (P25 / P1990) * q(2040) / Q25)
    pj[[length(pj) + 1]] <- data.frame(product=p, unit=k, window=w, form=f, A2a=round(a2a, 1), A2b=round(a2b, 1), A2a_cat=cat_of(a2a))
  }
}
hc <- do.call(rbind, hc); pj <- do.call(rbind, pj)
sk <- aggregate(ratio ~ product + window + form, hc, function(r) c(median_ratio=round(median(r), 2), median_abs_log2=round(median(abs(log2(r))), 2),
                within_2x=round(mean(abs(log2(r)) <= 1), 2)))
sk <- do.call(data.frame, sk); print(sk[order(sk$product, sk$window, sk$form), ], row.names=FALSE)
write.csv(sk, file.path(od, "critA_v03_window_choice_hindcast.csv"), row.names=FALSE)
write.csv(pj, file.path(od, "critA_v03_window_choice_A2.csv"), row.names=FALSE)
pj$unit <- sub("Predominantly ", "", pj$unit)
w <- reshape(pj[, c("product", "unit", "window", "form", "A2a")], idvar=c("product", "unit", "window"), timevar="form", direction="wide")
options(width=180); print(w[order(w$product != "tmf", w$window, w$unit), ], row.names=FALSE)
w2 <- reshape(pj[, c("product", "unit", "window", "form", "A2b")], idvar=c("product", "unit", "window"), timevar="form", direction="wide")
print(w2[w2$unit == "All three units", ], row.names=FALSE)
