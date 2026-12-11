## Criterion A (v03): hindcast test of the extrapolation forms used for A2, on the forest series inside Crezee peat (the series
## the post-2025 projections are fitted to), for each unit and product.
## Design: fit each form to the record up to an origin year (2011, 2013, 2015), predict cumulative loss over the next 8 years
## (to 2019, 2021, 2023; 2024 never enters a test window), compare with observed. Score = log2(predicted / observed).
## Forms (annual loss L = net fall in forest area, km2/yr):
##   linear          constant absolute loss = OLS slope of forest area on year, whole training record
##   recent mean     constant absolute loss = mean annual loss over the last 10 training years ("persistence")
##   proportional    constant % loss of remaining forest, end points of the training record (decelerating)
##   accel (all)     L = a*exp(b*t), quasi-Poisson, whole training record
##   accel (2000+)   same, training years after 2000 only (TMF; = accel (all) for Hansen)
##   accel (recent)  same, last 10 training years
##   logistic        L = K / (1 + exp(-r (t - t0))) (rise to a plateau), nls on the whole training record
## Then A2a / A2b for every form fitted to the full record with 2024 dropped (chained as in critA_14).
suppressPackageStartupMessages(library(ggplot2))
rle <- Sys.getenv("CONGO_RLE_DIR", ".")
od  <- file.path(rle, "Data/critA/v03"); fd <- file.path(rle, "Figures/critA")
s0  <- read.csv(file.path(od, "critA_v03_forest_series.csv"))
QV  <- "Crezee peat only (no buffer)"; PV <- grep("\\(main\\)", unique(s0$variant), value=TRUE)
units <- c("Predominantly Rain Fed (West)", "Predominantly Rain Fed (East)", "Predominantly River Fed (East)", "All three units")
forms <- c("linear", "recent mean", "proportional", "accel (all)", "accel (2000+)", "accel (recent)", "logistic")
cat_of <- function(x) ifelse(x >= 80, "CR", ifelse(x >= 50, "EN", ifelse(x >= 30, "VU", "LC")))

## returns a function giving predicted annual loss in years tt (> last training year), given training data
fit_form <- function(form, yr, Fo) {            # yr, Fo = training years and forest areas (annual, consecutive)
  y <- yr[-1]; L <- pmax(0, -diff(Fo)); n <- length(y); Fend <- Fo[length(Fo)]; ylast <- max(yr)
  rec <- y > ylast - 10
  ex <- function(w) { g <- suppressWarnings(glm(L[w] ~ I(y[w] - 2000), family=quasipoisson)); cf <- coef(g)
                      function(tt) exp(cf[1] + cf[2] * (tt - 2000)) }
  switch(form,
    "linear"        = { b <- -coef(lm(Fo ~ yr))[2]; function(tt) rep(max(b, 0), length(tt)) },
    "recent mean"   = { m <- mean(L[rec]); function(tt) rep(m, length(tt)) },
    "proportional"  = { k <- log(Fend / Fo[1]) / (ylast - min(yr)); function(tt) Fend * (exp(k * (tt - 1 - ylast)) - exp(k * (tt - ylast))) },
    "accel (all)"   = ex(rep(TRUE, n)),
    "accel (2000+)" = ex(y > 2000),
    "accel (recent)"= ex(rec),
    "logistic"      = { st <- list(K=max(L) * 1.2, r=0.2, t0=median(y))
      m <- tryCatch(nls(L ~ K / (1 + exp(-r * (y - t0))), start=st, algorithm="port", lower=c(0, 0, 1950), upper=c(10 * max(L) + 1, 2, 2100)),
                    error=function(e) NULL)
      if (is.null(m)) return(function(tt) rep(NA_real_, length(tt)))
      cf <- coef(m); function(tt) cf["K"] / (1 + exp(-cf["r"] * (tt - cf["t0"]))) })
}

hc <- list()
for (p in c("tmf", "hansen30")) for (k in units) {
  d <- s0[s0$product == p & s0$variant == QV & s0$unit == k, ]; d <- d[order(d$year), ]
  for (o in c(2011, 2013, 2015)) {
    tr <- d[d$year <= o, ]; te <- (o + 1):(o + 8)
    obs <- d$forest_km2[d$year == o] - d$forest_km2[d$year == o + 8]
    for (f in forms) {
      if (p == "hansen30" && f == "accel (2000+)") next
      pr <- sum(fit_form(f, tr$year, tr$forest_km2)(te))
      hc[[length(hc) + 1]] <- data.frame(product=p, unit=k, origin=o, form=f, observed_km2=obs, predicted_km2=pr, log2_ratio=log2(pr / obs))
    }
  }
}
hc <- do.call(rbind, hc)
write.csv(hc, file.path(od, "critA_v03_hindcast.csv"), row.names=FALSE)
sk <- do.call(rbind, lapply(split(hc, list(hc$product, hc$form), drop=TRUE), function(x) data.frame(product=x$product[1], form=x$form[1],
        n=sum(is.finite(x$log2_ratio)), median_abs_log2=median(abs(x$log2_ratio)), median_ratio=2^median(x$log2_ratio),
        within_25pct=mean(abs(x$log2_ratio) <= log2(1.25), na.rm=TRUE), within_2x=mean(abs(x$log2_ratio) <= 1, na.rm=TRUE))))
sk <- sk[order(sk$product != "tmf", sk$median_abs_log2), ]; num <- sapply(sk, is.numeric); sk[num] <- lapply(sk[num], round, 2)
write.csv(sk, file.path(od, "critA_v03_hindcast_skill.csv"), row.names=FALSE)
options(width=160); cat("\nHindcast skill (inside Crezee peat; 4 units x 3 origins; 8-year horizon)\n"); print(sk, row.names=FALSE)

## A2a / A2b with each form fitted to the full record, 2024 dropped (its loss is set to the mean of 2023 and 2025 for fitting)
pj <- list()
for (p in c("tmf", "hansen30")) for (k in units) {
  Q <- s0[s0$product == p & s0$variant == QV & s0$unit == k, ]; Q <- Q[order(Q$year), ]
  P <- s0[s0$product == p & s0$variant == PV & s0$unit == k, ]; P <- P[order(P$year), ]
  Fq <- Q$forest_km2; i24 <- which(Q$year == 2024); L <- -diff(Fq)
  L[i24 - 1] <- mean(L[c(i24 - 2, i24)]); Ffit <- Fq[1] - c(0, cumsum(L))           # series with 2024 loss replaced
  Q25 <- Fq[length(Fq)]; P25 <- P$forest_km2[P$year == 2025]
  P1990 <- if (1990 %in% P$year) P$forest_km2[P$year == 1990] else predict(lm(forest_km2 ~ year, P), data.frame(year=1990))
  for (f in forms) {
    if (p == "hansen30" && f == "accel (2000+)") next
    g <- fit_form(f, Q$year, Ffit)
    if (f == "proportional") { k2 <- log(Ffit[length(Ffit)] / Ffit[1]) / (2025 - min(Q$year)); proj <- function(t) Q25 * exp(k2 * (t - 2025)) }
    else proj <- function(t) max(0, Q25 - sum(g(2026:t)))
    a2a <- 100 * (1 - proj(2075) / Q25); a2b <- 100 * (1 - (P25 / P1990) * proj(2040) / Q25)
    pj[[length(pj) + 1]] <- data.frame(product=p, unit=k, form=f, A2a=round(a2a, 2), A2b=round(a2b, 2), A2a_cat=cat_of(a2a), A2b_cat=cat_of(a2b))
  }
}
pj <- do.call(rbind, pj); write.csv(pj, file.path(od, "critA_v03_hindcast_forms_A2.csv"), row.names=FALSE)
cat("\nA2a / A2b by form (inside Crezee peat after 2025; 2024 dropped from fits)\n"); print(pj, row.names=FALSE)

## figure: predicted / observed by form, points = unit x origin
hc$unit_s <- factor(sub("Predominantly ", "", hc$unit), sub("Predominantly ", "", units))
hc$product <- factor(hc$product, c("tmf", "hansen30"), c("JRC TMF", "Hansen GFC >= 30%"))
hc$form <- factor(hc$form, rev(forms))
g <- ggplot(hc[is.finite(hc$log2_ratio), ], aes(2^log2_ratio, form)) +
  annotate("rect", xmin=0.8, xmax=1.25, ymin=-Inf, ymax=Inf, fill="#e8f1ea") + geom_vline(xintercept=1, color="grey40") +
  geom_point(aes(color=unit_s, shape=factor(origin)), size=2.2, alpha=.85, position=position_jitter(height=.15, seed=1)) +
  facet_wrap(~product) + scale_x_log10(breaks=c(.25, .5, 1, 2, 4, 8), labels=c("0.25x", "0.5x", "1x", "2x", "4x", "8x")) +
  scale_color_manual(values=c("#13766d", "#b25236", "#864589", "#6b7024"), name=NULL) + scale_shape_manual(values=c(16, 17, 15), name="Fitted to") +
  labs(x="Predicted / observed forest loss over the next 8 years (log scale)", y=NULL,
       title="Hindcast test of A2 extrapolation forms (forest inside Crezee peat, v03 units)",
       subtitle="Each form fitted to the record up to 2011, 2013 or 2015 and used to predict the next 8 years (test windows end by 2023). Green band = within 25%.",
       caption="DRAFT. recent = last 10 training years. logistic = annual loss rising to a plateau.") +
  theme_minimal(base_size=10) + theme(legend.position="bottom", plot.title=element_text(face="bold"), strip.text=element_text(face="bold"),
                                       panel.grid.minor=element_blank(), plot.caption=element_text(hjust=0, color="grey40", size=8))
ggsave(file.path(fd, "A_v03_hindcast_forms.png"), g, width=11, height=6, dpi=220, bg="white")
cat("done\n")
