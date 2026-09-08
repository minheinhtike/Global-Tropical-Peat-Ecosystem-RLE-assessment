suppressPackageStartupMessages({
  library(terra)
  library(ggplot2)
})

source(file.path("R", "utils.R"))
source(file.path("R", "rle_categories.R"))
example_dir <- file.path(project_root(), "data", "example")
output_dir <- Sys.getenv("PEATLAND_RLE_EXAMPLE_OUTPUT_DIR", unset = example_dir)
output_dir <- ensure_dir(output_dir)
required <- file.path(example_dir, c(
  "historical_peat_proxy.tif", "current_extent.tif", "soil_moisture_example.tif",
  "ecosystem_boundary.gpkg"
))
if (any(!file.exists(required))) {
  source(file.path("workflows", "validation", "make_example_data.R"))
}

historical <- rast(file.path(example_dir, "historical_peat_proxy.tif"))
current <- rast(file.path(example_dir, "current_extent.tif"))
sm <- rast(file.path(example_dir, "soil_moisture_example.tif"))
cell_km2 <- prod(res(historical)) / 1e6
current_km2 <- global(!is.na(current), "sum", na.rm = TRUE)[1, 1] * cell_km2

a3 <- do.call(rbind, lapply(list(
  `Peat dominated` = 1,
  `Peat dominated + soil mosaic` = c(1, 2)
), function(classes) {
  historical_km2 <- global(historical %in% classes, "sum", na.rm = TRUE)[1, 1] * cell_km2
  decline <- 100 * (historical_km2 - current_km2) / historical_km2
  data.frame(historical_proxy_km2 = historical_km2, current_km2, decline_pct = decline)
}))
a3$scenario <- rownames(a3)
rownames(a3) <- NULL
a3$category <- vapply(a3$decline_pct, assign_category_a3, character(1))

# The synthetic collapse value exists only to exercise the equation.
collapse <- 0.10
severity <- (sm[[1]] - sm[[2]]) / (sm[[1]] - collapse) * 100
severity <- mask(severity, current)
c_result <- data.frame(
  indicator = "Synthetic soil moisture",
  reference = global(mask(sm[[1]], current), "mean", na.rm = TRUE)[1, 1],
  observed = global(mask(sm[[2]], current), "mean", na.rm = TRUE)[1, 1],
  collapse = collapse,
  mean_relative_severity_pct = global(severity, "mean", na.rm = TRUE)[1, 1],
  note = "Synthetic calculation test; not an RLE conclusion."
)

write.csv(a3, file.path(output_dir, "example_A3_results.csv"), row.names = FALSE)
write.csv(c_result, file.path(output_dir, "example_C_results.csv"), row.names = FALSE)

plot_df <- as.data.frame(c(historical, current), xy = TRUE, na.rm = FALSE)
plot_df$current_presence <- ifelse(is.na(plot_df$current_extent), 0, 1)
p <- ggplot(plot_df, aes(x, y)) +
  geom_raster(aes(fill = factor(gpm2_proxy_class))) +
  geom_contour(aes(z = current_presence), breaks = 0.5, colour = "#b2182b", linewidth = 0.8) +
  coord_equal() +
  scale_fill_manual(values = c("1" = "#2f6b4f", "2" = "#d9a441"), na.value = "white") +
  labs(title = "Synthetic A3 workflow test", fill = "Proxy class", x = NULL, y = NULL) +
  theme_void() +
  theme(legend.position = "bottom")
ggsave(file.path(output_dir, "example_A3_figure.png"), p, width = 6, height = 5, dpi = 160)

message("Example run complete. Results and figure are in ", output_dir, ".")
