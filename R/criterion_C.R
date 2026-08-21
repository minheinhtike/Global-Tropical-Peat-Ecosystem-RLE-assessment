suppressPackageStartupMessages({
  library(terra)
  library(ggplot2)
})

source(file.path("R", "utils.R"))

load_annual_stack <- function(folder, label) {
  files <- list.files(folder, pattern = "[.]tif$", full.names = TRUE)
  if (!length(files)) stop("No GeoTIFF files found for ", label, " in ", folder)
  years <- vapply(files, extract_year, integer(1))
  if (anyNA(years)) stop("Could not extract all years for ", label)
  if (anyDuplicated(years)) stop("Duplicate years for ", label, ": ", paste(unique(years[duplicated(years)]), collapse = ", "))
  ord <- order(years)
  files <- files[ord]
  years <- years[ord]
  raster <- rast(files)
  names(raster) <- paste0(label, "_", years)
  list(raster = raster, years = years, files = files)
}

zonal_time_series <- function(stack, years, zones, lookup, indicator, units) {
  # Weight geographic-grid cells by geodesic area. The correction is small
  # near the equator but prevents latitude-dependent bias and is explicit QC.
  cell_area <- cellSize(stack[[1]], unit = "km")
  numerator <- zonal(stack * cell_area, zones, fun = "sum", na.rm = TRUE)
  denominator <- zonal(ifel(is.na(stack), NA, cell_area), zones, fun = "sum", na.rm = TRUE)
  out <- numerator
  out[, -1] <- numerator[, -1, drop = FALSE] / denominator[, -1, drop = FALSE]
  names(out)[1] <- "zone_id"
  long <- reshape(
    as.data.frame(out),
    varying = names(out)[-1],
    v.names = "value",
    timevar = "layer",
    times = seq_along(years),
    direction = "long"
  )
  rownames(long) <- NULL
  long$year <- years[long$layer]
  long$ecosystem <- lookup$ecosystem[match(long$zone_id, lookup$zone_id)]
  long$indicator <- indicator
  long$units <- units
  long[c("ecosystem", "indicator", "year", "value", "units")]
}

period_summary <- function(x, first_years, recent_years) {
  ecosystems <- unique(x$ecosystem)
  do.call(rbind, lapply(ecosystems, function(ecosystem) {
    z <- x[x$ecosystem == ecosystem & is.finite(x$value), ]
    fit <- if (nrow(z) >= 3L) lm(value ~ year, data = z) else NULL
    data.frame(
      ecosystem = ecosystem,
      baseline = mean(z$value[z$year %in% first_years], na.rm = TRUE),
      recent = mean(z$value[z$year %in% recent_years], na.rm = TRUE),
      change = mean(z$value[z$year %in% recent_years], na.rm = TRUE) -
        mean(z$value[z$year %in% first_years], na.rm = TRUE),
      slope_per_year = if (is.null(fit)) NA_real_ else unname(coef(fit)[["year"]]),
      n_years = nrow(z),
      stringsAsFactors = FALSE
    )
  }))
}

run_criterion_C <- function(
    data_root = resolve_data_root(),
    output_root = file.path(project_root(), "outputs"),
    make_figures = TRUE) {
  table_dir <- ensure_dir(file.path(output_root, "tables"))
  figure_dir <- ensure_dir(file.path(output_root, "figures"))

  current_path <- file.path(data_root, "Indonesia", "peatland_shp", "2024_co1.shp")
  wtd_dir <- file.path(data_root, "Indonesia", "WTD1990_2015")
  sm4_dir <- file.path(data_root, "Indonesia", "ERA5_lvl4_SM")
  required <- c(current_path, wtd_dir, sm4_dir)
  missing <- required[!file.exists(required)]
  if (length(missing)) stop("Missing Criterion C input(s):\n", paste(missing, collapse = "\n"))

  wtd <- load_annual_stack(wtd_dir, "WTD")
  sm4 <- load_annual_stack(sm4_dir, "SM4")

  current <- vect(current_path)
  current$ecosystem <- normalise_ecosystem_name(current$Peat_lvl4)
  ecosystems <- sort(unique(current$ecosystem))
  lookup <- data.frame(ecosystem = ecosystems, zone_id = seq_along(ecosystems))
  current$zone_id <- lookup$zone_id[match(current$ecosystem, lookup$ecosystem)]

  wtd_zones <- rasterize(current, wtd$raster[[1]], field = "zone_id", fun = "max")
  sm4_zones <- rasterize(current, sm4$raster[[1]], field = "zone_id", fun = "max")

  wtd_ts <- zonal_time_series(
    wtd$raster, wtd$years, wtd_zones, lookup,
    "Modelled water-table depth", "native export units (likely m; metadata absent)"
  )
  sm4_ts <- zonal_time_series(
    sm4$raster, sm4$years, sm4_zones, lookup,
    "ERA5-Land soil water layer 4", "m3 m-3"
  )
  time_series <- rbind(wtd_ts, sm4_ts)

  wtd_summary <- period_summary(wtd_ts, 1990:1994, 2011:2015)
  sm4_summary <- period_summary(sm4_ts, 1990:1994, 2021:2025)
  wtd_summary$indicator <- "WTD"
  sm4_summary$indicator <- "ERA5-Land L4"
  diagnostics <- rbind(wtd_summary, sm4_summary)
  diagnostics$baseline <- round(diagnostics$baseline, 5)
  diagnostics$recent <- round(diagnostics$recent, 5)
  diagnostics$change <- round(diagnostics$change, 5)
  diagnostics$slope_per_year <- round(diagnostics$slope_per_year, 6)

  comparison <- data.frame(
    indicator = c("WTD", "ERA5-Land L2", "ERA5-Land L3", "ERA5-Land L4", "Depth-weighted L2-L3 root zone"),
    depth_or_meaning = c(
      "Direct modelled depth below/above the peat surface",
      "7-28 cm volumetric soil water",
      "28-100 cm volumetric soil water",
      "100-289 cm volumetric soil water",
      "21/93 x L2 + 72/93 x L3 (layer-thickness weighting)"
    ),
    available_period = c("1990-2015 (23 irregular annual files)", "Not acquired", "Not acquired", "1990-2025 annual means", "Not computable without L2 and L3"),
    ecological_rationale = c(
      "Most direct diagnostic of drainage, peat aeration, oxidation and fire susceptibility",
      "Shallow root/evaporative zone; sensitive to short-term surface drying",
      "Main rooting/upper-peat zone; potentially relevant to vegetation stress and drying",
      "Deep model layer; weak match to shallow peat hydrology and likely damped response",
      "Reproducible depth-weighted root-zone sensitivity metric, not a collapse threshold"
    ),
    reference_collapse_support = c(
      "Reference provenance incomplete; 40 and 100 cm are management/impact sensitivity values, not universal collapse states",
      "No project data or defensible universal collapse state",
      "No project data or defensible universal collapse state",
      "The existing 0.15 m3 m-3 threshold is unsupported for tropical peat collapse",
      "No defensible universal collapse state"
    ),
    main_limitation = c(
      "Source/scale metadata absent from exports; missing years; coarse global model; 50-year window is extrapolated",
      "Unavailable in the workspace; ERA5-Land mineral-soil parameterisation",
      "Unavailable in the workspace; ERA5-Land mineral-soil parameterisation",
      "Annual mean and deep layer conceal ecologically important dry-season and shallow-root-zone change",
      "Requires L2/L3 monthly data and region-specific seasonality"
    ),
    recommended_use = c(
      "Primary diagnostic after provenance/unit validation; formal RLE use requires an expert-supported collapse state",
      "Acquire monthly data and test as sensitivity evidence",
      "Acquire monthly data and test as preferred soil-moisture sensitivity",
      "Secondary diagnostic only",
      "Sensitivity metric after monthly L2/L3 acquisition"
    ),
    stringsAsFactors = FALSE
  )

  result_rows <- list()
  k <- 1L
  for (ecosystem in ecosystems) {
    wd <- wtd_summary[wtd_summary$ecosystem == ecosystem, ]
    for (criterion in c("C1", "C2", "C3")) {
      result_rows[[k]] <- data.frame(
        ecosystem = ecosystem,
        criterion = criterion,
        primary_indicator = "WTD (provisional diagnostic)",
        reference_state = if (criterion == "C1") sprintf("1990-1994 mean: %.3f native units (likely m; metadata absent)", wd$baseline) else NA_character_,
        observed_state = if (criterion == "C1") sprintf("2011-2015 mean: %.3f native units (likely m; metadata absent)", wd$recent) else NA_character_,
        collapse_state = NA_character_,
        relative_severity_pct = NA_real_,
        extent_affected_pct = NA_real_,
        category = "DD",
        reason = switch(
          criterion,
          C1 = "No validated input provenance/unit scale or universal collapse state; available series is not a complete observed 50-year window.",
          C2 = "No defensible future hydrological projection and no validated collapse state.",
          C3 = "No historical reference state near 1750 and no validated collapse state."
        ),
        stringsAsFactors = FALSE
      )
      k <- k + 1L
    }
  }
  results <- do.call(rbind, result_rows)

  sm4_min <- min(global(sm4$raster, "min", na.rm = TRUE)[, 1], na.rm = TRUE)
  sm4_max <- max(global(sm4$raster, "max", na.rm = TRUE)[, 1], na.rm = TRUE)

  qc <- data.frame(
    check = c(
      "WTD years present", "WTD years missing in nominal 1990-2015 range",
      "WTD sign/scale", "ERA5 L4 physical range", "ERA5 layers available", "Pixel weighting",
      "Existing WTD 50-year C1", "Existing C3 implementation", "Severity clamping"
    ),
    finding = c(
      paste(wtd$years, collapse = ", "),
      paste(setdiff(1990:2015, wtd$years), collapse = ", "),
      "Positive values are treated as deeper water tables. Values and grid resemble metre-scale GLOBGM output, but the exports do not document source, unit or sign conversion; legacy code used 100 while website text called this 1 m.",
      sprintf("Observed full-stack range %.4f to %.4f m3 m-3.", sm4_min, sm4_max),
      "Only Layer 4 annual means are present; Layers 2 and 3 are absent.",
      "Ecosystem means use geodesic cell-area weights on each native geographic grid.",
      "Legacy code predicts 1965 from a series beginning in 1990, extrapolating 25 years beyond the record.",
      "Legacy code compares 1990 with 2015 but labels the result C3; this is not a historical-since-1750 assessment.",
      "Legacy code clamps severity to 0-100 before diagnosing equation, threshold or sign errors."
    ),
    stringsAsFactors = FALSE
  )

  write.csv(results, file.path(table_dir, "criterion_C_results.csv"), row.names = FALSE)
  write.csv(comparison, file.path(table_dir, "criterion_C_indicator_comparison.csv"), row.names = FALSE)
  write.csv(diagnostics, file.path(table_dir, "criterion_C_diagnostics.csv"), row.names = FALSE)
  write.csv(time_series, file.path(table_dir, "criterion_C_time_series.csv"), row.names = FALSE)
  write.csv(qc, file.path(table_dir, "criterion_C_quality_control.csv"), row.names = FALSE)

  if (make_figures) {
    p <- ggplot(time_series, aes(year, value, colour = ecosystem)) +
      geom_line(linewidth = 0.6) +
      geom_point(size = 0.8) +
      facet_wrap(~ indicator, scales = "free_y", ncol = 1) +
      labs(
        title = "Criterion C hydrological diagnostics",
        subtitle = "Annual ecosystem means; trends are diagnostic and not formal RLE severity estimates",
        x = NULL, y = "Indicator value", colour = "Ecosystem",
        caption = "WTD export source/units/sign require provenance validation; ERA5-Land L4 represents 100-289 cm."
      ) +
      theme_minimal(base_size = 10) +
      theme(legend.position = "bottom", plot.title = element_text(face = "bold"))
    ggsave(file.path(figure_dir, "criterion_C_time_series.png"), p, width = 9, height = 7, dpi = 220)

    # A spatial diagnostic only: change in native WTD export values. It is not
    # converted to relative severity because the unit/sign/collapse model is
    # not validated.
    wtd_baseline <- mean(wtd$raster[[wtd$years %in% 1990:1994]], na.rm = TRUE)
    wtd_recent <- mean(wtd$raster[[wtd$years %in% 2011:2015]], na.rm = TRUE)
    wtd_change <- mask(wtd_recent - wtd_baseline, wtd_zones)
    change_sample <- spatSample(
      abs(wtd_change), size = 100000, method = "regular", na.rm = TRUE,
      as.df = TRUE
    )[[1]]
    change_limit <- as.numeric(stats::quantile(change_sample, 0.98, na.rm = TRUE))
    png(file.path(figure_dir, "criterion_C_wtd_change.png"), width = 2200, height = 1200, res = 220)
    par(mar = c(3.2, 3.5, 4.8, 7.5))
    plot(
      wtd_change,
      col = hcl.colors(21, "Blue-Red 3"),
      range = c(-change_limit, change_limit),
      fill_range = TRUE,
      axes = TRUE,
      plg = list(title = "Recent minus baseline\n(native export units)", digits = 2),
      main = "WTD spatial-change diagnostic (1990–1994 to 2011–2015)"
    )
    north(xy = c(124, 3.8), type = 1, d = 1.8, cex = 0.8)
    sbar(d = 500, xy = "bottomleft", type = "bar", divs = 5, below = "km", cex = 0.65)
    mtext(
      "Diagnostic only; symmetric colour range clipped at the 98th percentile; source, units and sign require validation",
      side = 1, line = 2.2, cex = 0.62
    )
    dev.off()
  }

  invisible(list(results = results, comparison = comparison, diagnostics = diagnostics, qc = qc))
}

if (sys.nframe() == 0L) run_criterion_C()
