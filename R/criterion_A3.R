suppressPackageStartupMessages({
  library(terra)
  library(ggplot2)
})

source(file.path("R", "utils.R"))
source(file.path("R", "rle_categories.R"))
source(file.path("R", "rle_workflow.R"))

run_criterion_A3 <- function(
    data_root = resolve_data_root(),
    output_root = file.path(project_root(), "outputs"),
    make_figures = TRUE) {
  table_dir <- ensure_dir(file.path(output_root, "tables"))
  figure_dir <- ensure_dir(file.path(output_root, "figures"))

  gpm_archive <- file.path(data_root, "GPM2022_GMC.zip")
  current_path <- file.path(data_root, "Indonesia", "peatland_shp", "2024_co1.shp")
  region_dir <- file.path(data_root, "Indonesia", "Regional_Shp")
  required <- c(gpm_archive, current_path, file.path(region_dir, paste0(
    c("Sumatra", "Kalimantan", "Maluku", "Papua", "Inland_Papua"), ".shp"
  )))
  missing <- required[!file.exists(required)]
  if (length(missing)) stop("Missing A3 input(s):\n", paste(missing, collapse = "\n"))

  gpm <- read_gpm2_archive(gpm_archive)
  current <- vect(current_path)
  if (!"Peat_lvl4" %in% names(current)) stop("Current extent lacks Peat_lvl4 field.")
  current$ecosystem <- normalise_ecosystem_name(current$Peat_lvl4)
  current$area_km2 <- expanse(current, unit = "km", transform = TRUE)
  current_areas <- stats::aggregate(current$area_km2, list(ecosystem = current$ecosystem), sum)
  names(current_areas)[2] <- "current_km2"

  region_files <- c(
    Sumatra = "Sumatra.shp",
    Kalimantan = "Kalimantan.shp",
    Maluku = "Maluku.shp",
    Papua = "Papua.shp",
    `Inland Papua` = "Inland_Papua.shp"
  )

  calculate_area <- function(region_name, classes) {
    region <- vect(file.path(region_dir, unname(region_files[[region_name]])))
    proxy <- crop(gpm, region, mask = TRUE)
    area <- cellSize(proxy, unit = "km")
    selected <- ifel(proxy %in% classes, area, NA)
    as.numeric(global(selected, "sum", na.rm = TRUE)[1, 1])
  }

  scenarios <- data.frame(
    scenario = c("Peat dominated", "Peat dominated + soil mosaic"),
    classes = I(list(1, c(1, 2))),
    stringsAsFactors = FALSE
  )

  result_list <- list()
  k <- 1L
  for (ecosystem in names(region_files)) {
    current_area <- current_areas$current_km2[current_areas$ecosystem == ecosystem]
    if (length(current_area) != 1L) stop("Could not resolve current area for ", ecosystem)

    for (i in seq_len(nrow(scenarios))) {
      historical_area <- calculate_area(ecosystem, scenarios$classes[[i]])
      comparable <- is.finite(historical_area) && historical_area > 0 && current_area <= historical_area
      decline <- if (comparable) calculate_percentage_decline(historical_area, current_area) else NA_real_
      result_list[[k]] <- data.frame(
        ecosystem = ecosystem,
        scenario = scenarios$scenario[[i]],
        historical_proxy_km2 = historical_area,
        current_km2 = current_area,
        decline_pct = decline,
        proxy_threshold_category = assign_category_a3(decline),
        formal_A3_category = "DD",
        comparable = comparable,
        stringsAsFactors = FALSE
      )
      k <- k + 1L
    }
  }

  results <- do.call(rbind, result_list)
  results$historical_proxy_km2 <- round(results$historical_proxy_km2, 2)
  results$current_km2 <- round(results$current_km2, 2)
  results$decline_pct <- round(results$decline_pct, 2)
  results$interpretation <- paste(
    "Historical potential-extent proxy; not observed 1750 forest extent.",
    "Formal A3 remains DD because GPM2 is an inclusive peat/organic-soil synthesis,",
    "has no 1750 time stamp, and its producer reports overestimation in Indonesia/Malaysia."
  )

  sensitivity <- stats::reshape(
    results[c("ecosystem", "scenario", "decline_pct", "proxy_threshold_category")],
    idvar = "ecosystem", timevar = "scenario", direction = "wide"
  )
  names(sensitivity) <- make.names(names(sensitivity))
  write.csv(results, file.path(table_dir, "criterion_A3_results.csv"), row.names = FALSE)
  write.csv(sensitivity, file.path(table_dir, "criterion_A3_sensitivity.csv"), row.names = FALSE)

  if (make_figures) {
    plot_data <- results
    p <- ggplot(plot_data, aes(x = reorder(ecosystem, decline_pct), y = decline_pct, fill = scenario)) +
      geom_col(position = position_dodge(width = 0.75), width = 0.68) +
      geom_hline(yintercept = c(50, 70, 90), linetype = c("dotted", "dashed", "solid"), colour = "grey40") +
      coord_flip() +
      scale_fill_manual(values = c("Peat dominated" = "#2f6b4f", "Peat dominated + soil mosaic" = "#d9a441")) +
      labs(
        title = "Criterion A3 historical potential-extent proxy",
        subtitle = "Threshold categories are sensitivity evidence; formal A3 remains Data Deficient",
        x = NULL, y = "Apparent reduction (%)", fill = "GPM2 scenario",
        caption = "GPM2 is not an observed 1750 forest map and is known to overestimate peat extent in Indonesia/Malaysia."
      ) +
      theme_minimal(base_size = 11) +
      theme(legend.position = "bottom", plot.title = element_text(face = "bold"))
    ggsave(file.path(figure_dir, "criterion_A3_sensitivity.png"), p, width = 9, height = 5.4, dpi = 220)

    # Map on the native ~1 km GPM2 grid so the figure does not imply the
    # precision of the 30 m current-extent input. This is a visual comparison,
    # not the source of the tabulated geodesic area estimates above.
    regions <- lapply(unname(region_files), function(path) vect(file.path(region_dir, path)))
    scope <- do.call(rbind, regions)
    proxy <- crop(gpm, scope, mask = TRUE)
    current_grid <- rasterize(current, proxy, field = 1, touches = TRUE)
    state <- ifel(
      proxy %in% c(1, 2) & !is.na(current_grid), 2,
      ifel(proxy %in% c(1, 2) & is.na(current_grid), 1,
        ifel(!(proxy %in% c(1, 2)) & !is.na(current_grid), 3, NA)
      )
    )
    names(state) <- "comparison"
    state <- as.factor(state)
    levels(state) <- data.frame(
      ID = 1:3,
      comparison = c(
        "Potential proxy not mapped as current",
        "Proxy/current overlap",
        "Current outside proxy"
      )
    )

    png(file.path(figure_dir, "criterion_A3_overlap_map.png"), width = 2200, height = 1200, res = 220)
    par(mar = c(3.2, 3.5, 4.8, 1.5))
    plot(
      state,
      col = c("#d9c49c", "#2f6b4f", "#b2182b"),
      axes = TRUE,
      legend = "topright",
      plg = list(title = "Mapped relationship", cex = 0.68, bg = "white"),
      main = "Criterion A3 historical potential-extent proxy and current ecosystem"
    )
    lines(scope, col = "#333333", lwd = 0.55)
    north(xy = c(124, 3.8), type = 1, d = 1.8, cex = 0.8)
    sbar(d = 500, xy = "bottomleft", type = "bar", divs = 5, below = "km", cex = 0.65)
    mtext(
      "GPM2 peat-dominated + soil-mosaic scenario; MapBiomas-derived 2024 extent; WGS 84 (~1 km display grid)",
      side = 1, line = 2.2, cex = 0.62
    )
    dev.off()
  }

  invisible(results)
}
