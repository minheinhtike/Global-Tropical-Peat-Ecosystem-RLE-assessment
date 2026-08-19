# ==============================================================================
# IUCN RED LIST OF ECOSYSTEMS: CRITERION A TIME-SERIES ASSESSMENT
# Ecosystem: Indonesian Peatlands (MapBiomas Class 76)
# Approach: Log-linear regression on annual data (1985-2023)
# ==============================================================================

# Author: Dr. Min Hein Htike (IUCN - Asia Regional Office)
# Date: 25/07/2026


#-------------------------------------------------------------------------------
# Load Required Packages
#-------------------------------------------------------------------------------
library(sf)
library(terra)
library(exactextractr)
library(tidyverse)
library(exactextractr)
library(redlistr)
library(tidyterra)
library(ggspatial)
library(dplyr)
library(knitr)
library(kableExtra)

# ==============================================================================
# 1. CRITERION A
# ==============================================================================
# ------------------------------------------------------------------------------
# 1.1. LOAD SPATIAL DATA
# ------------------------------------------------------------------------------

# Load the Sumatra ecosystem unit
eco_unit <- st_read("C:/iucn/OneDrive - IUCN International Union for Conservation of Nature/iucn/Global_PeatLand_RLE/Indonesia/Regional_Shp/Sumatra.shp")

# Load all annual MapBiomas rasters as a multi-layer SpatRaster stack
raster_files <- list.files("C:/iucn/OneDrive - IUCN International Union for Conservation of Nature/iucn/Global_PeatLand_RLE/Indonesia/MapBiomas_donwload", pattern = "\\.tif$", full.names = TRUE)
years <- 1990:2024 # Adjust based on your actual data availability
mb_stack <- rast(raster_files)
names(mb_stack) <- paste0("Year_", years)

# ------------------------------------------------------------------------------
# 1.2. CROP AND MASK TO REDUCE MEMORY FOOTPRINT
# ------------------------------------------------------------------------------

# CRITICAL STEP: Ensure the shapefile and raster share the exact same CRS.
# If they don't, we project the vector to match the raster (vector projection is much faster than raster projection).
if (st_crs(eco_unit)$wkt != crs(mb_stack)) {
  message("Projections do not match. Reprojecting the shapefile to match the MapBiomas raster...")
  eco_unit <- st_transform(eco_unit, crs(mb_stack))
}

# Crop and Mask in one highly efficient step using terra.
# crop() reduces the overall bounding box. mask=TRUE sets everything outside the exact Sumatra polygons to NA.
message("Cropping and masking the raster stack. This may take a moment depending on disk speed...")
mb_stack_cropped <- crop(mb_stack, eco_unit, mask = TRUE)

# Optional but recommended: Remove the pointer to the full uncropped stack to keep the environment clean
rm(mb_stack)
gc() # Trigger garbage collection to free up RAM

# ------------------------------------------------------------------------------
# 1.3. PROCEED WITH RECLASSIFICATION ON THE LIGHTWEIGHT STACK
# ------------------------------------------------------------------------------

# Create a reclassification matrix to isolate Peatland (Class 76) -> 1, else -> 0
reclass_matrix <- matrix(c(0, 75, 0,   76, 76, 1,   77, 255, 0), ncol = 3, byrow = TRUE)

# Reclassify the cropped stack (this will now run exponentially faster)
message("Reclassifying to isolate MapBiomas class 76...")
peat_stack <- classify(mb_stack_cropped, reclass_matrix, right = NA)

# Calculate pixel area in km2 based on the cropped raster
pixel_area_km2 <- cellSize(peat_stack[[1]], unit = "km")

# Multiply binary stack by pixel area to get true area per pixel per year
peat_area_stack <- peat_stack * pixel_area_km2

# Now you can safely run exact_extract!
# ------------------------------------------------------------------------------
# 1.4. EXTRACT ANNUAL EXTENTS (ZONAL STATISTICS)
# ------------------------------------------------------------------------------
message("Extracting annual peatland extents...")

# Extract total area (km2) of class 76 within the Sumatra unit
annual_extraction <- exact_extract(peat_area_stack, eco_unit, 'sum')

# Wrangle data into a clean dataframe
annual_data <- annual_extraction %>%
  summarise(across(everything(), sum, na.rm = TRUE)) %>% 
  pivot_longer(cols = everything(), names_to = "Year", values_to = "Area_km2") %>%
  mutate(Year = as.numeric(str_remove(Year, "sum\\.Year_"))) 

print("Observed Annual Peatland Extent (1990-2024):")
print(annual_data)

# ------------------------------------------------------------------------------
# 1.5. CRITERION A CALCULATION USING REDLISTR PACKAGE
# ------------------------------------------------------------------------------
message("Calculating Criterion A using redlistr::getDeclineStats()...")

# Filter data to just the start (1990) and end (2024) years for Point-to-Point calculation
p2p_data <- annual_data %>% filter(Year %in% c(1990, 2024))

# Set the Historical 1750 Area (REQUIRED for A3). 
# Note: You MUST change this '50000' to your actual proxy historical baseline in km2.
area_1750 <- NA
area_1990 <- p2p_data$Area_km2[p2p_data$Year == 1990]
area_2024 <- p2p_data$Area_km2[p2p_data$Year == 2024]

# Use redlistr to automatically calculate the Proportional Rate of Change (PRC)
# and extrapolate/interpolate to the required 50-year timeframes.
# A1 = Past 50 years (1974-2024)
# A2b = Future 50 years (2024-2074)
decline_stats <- getDeclineStats(
  A.t1 = area_1990,
  year.t1 = 1990,
  A.t2 = area_2024,
  year.t2 = 2024,
  methods = "PRD"
)

# The function returns a dataframe. We extract the PRD value (50-year % decline)
current_prd <- decline_stats$PRD

area_50_past <- extrapolateEstimate(A.t1 = area_2024, year.t1 = 2024, 
                                    nYears = -50, PRD = current_prd)

decline_50yr <- ((area_50_past$A.PRD.t3 - area_2024) / area_50_past$A.PRD.t3) * 100
# Criterion A3 is calculated by comparing the historical baseline directly to present day
# decline_A3 <- ((area_1750 - area_2024) / area_1750) * 100
decline_A3 <- NA

# ------------------------------------------------------------------------------
# 1.6. ASSIGN IUCN RLE CATEGORIES
# ------------------------------------------------------------------------------

assign_category_A1_A2 <- function(decline) {
  if (is.na(decline)) return("DD")
  if (decline >= 80) return("CR")
  if (decline >= 50) return("EN")
  if (decline >= 30) return("VU")
  return("LC")
}

assign_category_A3 <- function(decline) {
  if (is.na(decline)) return("DD")
  if (decline >= 90) return("CR")
  if (decline >= 70) return("EN")
  if (decline >= 50) return("VU")
  return("LC")
}

# Compile final results table
# Because the exponential PRC method is constant, A1 and A2b declines are identical.
results_table <- data.frame(
  Criterion = c("A1 (Past 50y)", "A2b (Future 50y)", "A3 (Since 1750)"),
  Timeframe = c("1974 - 2024", "2024 - 2074", "1750 - 2024"),
  Calculated_Decline_Pct = round(c(decline_50yr, decline_50yr, decline_A3), 2),
  Risk_Category = c(
    assign_category_A1_A2(decline_50yr),
    assign_category_A1_A2(decline_50yr),
    assign_category_A3(decline_A3)
  )
)

print("=== IUCN RLE CRITERION A ASSESSMENT RESULTS (Sumatra) ===")
print(results_table)

# Optional: Quick Visual Check of the Trend
plot(annual_data$Year, annual_data$Area_km2, 
     type = "b", pch = 19, col = "blue", 
     main = "Tropical Peat Ecosystem of Sumatra Extent (1990-2024)",
     xlab = "Year", ylab = "Area (km2)")

# ==============================================================================
# 2. CRITERION B
# ==============================================================================
# ------------------------------------------------------------------------------
# 2.1. PREPARE CURRENT ECOSYSTEM EXTENT
# ------------------------------------------------------------------------------

message("Preparing 2024 ecosystem extent for Criterion B...")

peat_2024 <- peat_stack[["Year_2024"]]

# Use a true equal-area CRS in metres
# IMPORTANT: do not use EPSG:4326 for AOO/EOO area calculation
equal_area_crs <- "EPSG:6933"

peat_2024_ea <- terra::project(peat_2024, equal_area_crs, method = "near")

# Convert raster to polygon
peat_poly <- terra::as.polygons(peat_2024_ea, trunc = TRUE, dissolve = TRUE)
peat_sf <- st_as_sf(peat_poly)

# Check raster attribute column
print(names(peat_sf))

# Keep peatland class only
peat_extent_sf <- peat_sf %>%
  filter(Year_2024 == 1) %>%
  st_make_valid()

if (nrow(peat_extent_sf) == 0) {
  stop("No peatland pixels found. Check the raster value and column name.")
}

peat_extent_sp <- as(peat_extent_sf, "Spatial")

# ------------------------------------------------------------------------------
# 2.2. CALCULATE B1: EXTENT OF OCCURRENCE
# ------------------------------------------------------------------------------

message("Calculating B1: EOO...")

eoo_polygon <- makeEOO(peat_extent_sp)

eoo_sf <- st_as_sf(eoo_polygon) %>%
  st_make_valid()

eoo_area_km2 <- as.numeric(st_area(eoo_sf)) / 1e6

# ------------------------------------------------------------------------------
# 2.3. CALCULATE B2: AREA OF OCCUPANCY
# ------------------------------------------------------------------------------

message("Calculating B2: AOO...")

grid_size_m <- 10000   # 10 km x 10 km

aoo_grid_sp <- makeAOOGrid(peat_extent_sp, grid.size = grid_size_m)

# Important CRS fix
aoo_grid_sf <- st_as_sf(aoo_grid_sp) %>%
  st_set_crs(st_crs(peat_extent_sf)) %>%
  st_make_valid()

peat_extent_sf <- st_transform(peat_extent_sf, st_crs(aoo_grid_sf))

aoo_grid_sf$occupied <- lengths(st_intersects(aoo_grid_sf, peat_extent_sf)) > 0

aoo_occupied_sf <- aoo_grid_sf %>%
  filter(occupied)

aoo_cells <- nrow(aoo_occupied_sf)
aoo_area_km2 <- aoo_cells * 100

# ------------------------------------------------------------------------------
# 2.4. ASSIGN IUCN RLE CATEGORIES
# ------------------------------------------------------------------------------

assign_B1 <- function(eoo) {
  if (eoo <= 2000) return("CR")
  if (eoo <= 20000) return("EN")
  if (eoo <= 50000) return("VU")
  return("LC")
}

assign_B2 <- function(aoo) {
  if (aoo <= 2) return("CR")
  if (aoo <= 20) return("EN")
  if (aoo <= 50) return("VU")
  return("LC")
}

cat_B1 <- assign_B1(eoo_area_km2)
cat_B2 <- assign_B2(aoo_cells)

results_B <- data.frame(
  Criterion = c("B1 (EOO)", "B2 (AOO)"),
  Unit = c("km2", "10x10 km cells"),
  Value = c(round(eoo_area_km2, 2), aoo_cells),
  Area_km2 = c(round(eoo_area_km2, 2), aoo_area_km2),
  Risk_Category = c(cat_B1, cat_B2)
)

print("=== IUCN RLE CRITERION B RESULTS ===")
print(results_B)

# ------------------------------------------------------------------------------
# 2.5. PREPARE MAP LAYERS
# ------------------------------------------------------------------------------

message("Preparing map layers...")

idn_bdy_sf <- st_read(
  "C:/GIT_R/Indonesia_RLE_R/GIS_Data/geoBoundaries-IDN-ADM0-all/geoBoundaries-IDN-ADM0.shp"
)

peat_plot_sf <- st_transform(peat_extent_sf, 4326)
eoo_plot_sf  <- st_transform(eoo_sf, 4326)
aoo_plot_sf  <- st_transform(aoo_occupied_sf, 4326)

idn_bdy_sf <- st_transform(idn_bdy_sf, 4326)

eoo_bbox <- st_bbox(eoo_plot_sf)

# Create EOO bounding box polygon for inset indicator
extent_box_sf <- st_as_sfc(eoo_bbox) %>%
  st_as_sf() %>%
  st_set_crs(4326)

# ------------------------------------------------------------------------------
# 2.6. MAIN MAP
# ------------------------------------------------------------------------------

main_map <- ggplot() +
  geom_sf(
    data = idn_bdy_sf,
    fill = "transparent",
    color = "grey50",
    linewidth = 0.4
  ) +
  geom_sf(
    data = peat_plot_sf,
    aes(fill = "Peatland Extent", color = "Peatland Extent"),
    linewidth = 0.1
  ) +
  geom_sf(
    data = aoo_plot_sf,
    aes(fill = "AOO Grid (10x10 km)", color = "AOO Grid (10x10 km)"),
    alpha = 0.25,
    linewidth = 0.25
  ) +
  geom_sf(
    data = eoo_plot_sf,
    aes(fill = "EOO Boundary", color = "EOO Boundary"),
    alpha = 0.1,
    linetype = "dashed",
    linewidth = 0.8
  ) +
  
  labs(
    title = "Criterion B: Spatial Distribution of Sumatra Peatlands",
    subtitle = paste0(
      "EOO: ", round(eoo_area_km2, 1), " km2 | ",
      "AOO: ", aoo_cells, " cells = ", aoo_area_km2, " km2"
    ),
    x = "Longitude",
    y = "Latitude"
  ) +
  
  scale_fill_manual(
    name = "RLE Features",
    values = c(
      "EOO Boundary" = "lightblue",
      "AOO Grid (10x10 km)" = "gray70",
      "Peatland Extent" = "#E69F00"
    )
  ) +
  
  scale_color_manual(
    name = "RLE Features",
    values = c(
      "EOO Boundary" = "blue",
      "AOO Grid (10x10 km)" = "gray40",
      "Peatland Extent" = "#E69F00"
    )
  ) +
  
  coord_sf(
    xlim = c(eoo_bbox["xmin"], eoo_bbox["xmax"]),
    ylim = c(eoo_bbox["ymin"], eoo_bbox["ymax"]),
    expand = TRUE
  ) +
  
  annotation_scale(
    location = "bl",
    width_hint = 0.35,
    text_cex = 0.8,
    height = unit(0.1, "cm"),
    tick_height = 0.2
  ) +
  
  annotation_north_arrow(
    location = "tr",
    which_north = "true",
    pad_x = unit(0.1, "in"),
    pad_y = unit(0.1, "in"),
    style = north_arrow_fancy_orienteering
  ) +
  
  theme_minimal() +
  theme(
    panel.border = element_rect(color = "black", fill = NA, linewidth = 1),
    legend.position = "bottom",
    legend.direction = "horizontal",
    legend.title = element_text(face = "bold"),
    panel.grid.major = element_line(color = "gray90"),
    plot.title = element_text(face = "bold", size = 14)
  )

# ------------------------------------------------------------------------------
# 2.7. EXTENT INDICATOR INSET MAP
# ------------------------------------------------------------------------------

inset_map <- ggplot() +
  geom_sf(
    data = idn_bdy_sf,
    fill = "grey92",
    color = "grey45",
    linewidth = 0.25
  ) +
  geom_sf(
    data = extent_box_sf,
    fill = NA,
    color = "red",
    linewidth = 0.8
  ) +
  labs(title = "") +
  theme_void() +
  theme(
    plot.title = element_text(size = 8, face = "bold", hjust = 0.5),
    panel.border = element_rect(color = "black", fill = NA, linewidth = 0.6)
  )

# ------------------------------------------------------------------------------
# 2.8. COMBINE MAIN MAP AND INSET
# ------------------------------------------------------------------------------

final_map <- main_map +
  annotation_custom(
    grob = ggplotGrob(inset_map),
    xmin = eoo_bbox["xmin"],
    xmax = eoo_bbox["xmin"] + (eoo_bbox["xmax"] - eoo_bbox["xmin"]) * 0.32,
    ymin = eoo_bbox["ymax"] - (eoo_bbox["ymax"] - eoo_bbox["ymin"]) * 1.5,
    ymax = eoo_bbox["ymax"]
  )

final_map

#===============================================================================
# 3. Criterion C
#===============================================================================
# IUCN RLE CRITERION C: ABIOTIC DEGRADATION
# Indicators:
#   1) Water Table Depth / WTD, 1990–2015
#   2) ERA5-Land Soil Moisture Layer 4, 1990–2025

# ------------------------------------------------------------------------------
# 3.0. USER SETTINGS
# ------------------------------------------------------------------------------

wtd_dir <- "C:/iucn/OneDrive - IUCN International Union for Conservation of Nature/iucn/Global_PeatLand_RLE/Indonesia/WTD1990_2015"
era5_dir <- "C:/iucn/OneDrive - IUCN International Union for Conservation of Nature/iucn/Global_PeatLand_RLE/Indonesia/ERA5_lvl4_SM"

equal_area_crs <- "EPSG:6933"

# Collapse thresholds
# Adjust these based on expert justification/literature
collapse_wtd <- 100.0      # WTD collapse threshold
collapse_sm4 <- 0.15      # ERA5-Land Layer 4 soil moisture collapse threshold, m3/m3

# Degradation direction
# For both indicators, lower value = worse drying
wtd_direction <- "increase"
sm4_direction <- "decrease"

# Assessment years
wtd_reference_year <- 1990
wtd_current_year   <- 2015

sm4_reference_year <- 1990
sm4_current_year   <- 2025

future_window <- 50

# ------------------------------------------------------------------------------
# 3.1. HELPER FUNCTIONS
# ------------------------------------------------------------------------------

load_time_stack <- function(folder, prefix) {
  
  files <- list.files(folder, pattern = "\\.tif$", full.names = TRUE)
  
  if (length(files) == 0) {
    stop(paste0("No tif files found in: ", folder))
  }
  
  years <- as.numeric(str_extract(basename(files), "\\d{4}"))
  
  if (any(is.na(years))) {
    stop(paste0("Could not extract 4-digit years from ", prefix, " filenames."))
  }
  
  ord <- order(years)
  files <- files[ord]
  years <- years[ord]
  
  r <- rast(files)
  names(r) <- paste0(prefix, "_", years)
  
  return(list(raster = r, years = years))
}

make_trend_prediction <- function(r_stack, years, target_year) {
  
  x_mean <- mean(years)
  x_dev  <- years - x_mean
  SSx    <- sum(x_dev^2)
  
  y_mean <- mean(r_stack, na.rm = TRUE)
  slope  <- sum(r_stack * x_dev, na.rm = TRUE) / SSx
  int    <- y_mean - slope * x_mean
  
  pred <- int + slope * target_year
  
  return(pred)
}

calc_relative_severity <- function(reference, observed, collapse, direction = "decrease") {
  
  if (direction == "decrease") {
    severity <- ((reference - observed) / (reference - collapse)) * 100
  } else {
    severity <- ((observed - reference) / (collapse - reference)) * 100
  }
  
  severity <- clamp(severity, lower = 0, upper = 100, values = TRUE)
  return(severity)
}

calc_extent_percent <- function(severity_raster, severity_threshold) {
  
  degraded <- severity_raster >= severity_threshold
  
  degraded_area <- cellSize(severity_raster, unit = "km") * degraded
  total_area    <- cellSize(severity_raster, unit = "km") * !is.na(severity_raster)
  
  degraded_km2 <- global(degraded_area, "sum", na.rm = TRUE)[1, 1]
  total_km2    <- global(total_area, "sum", na.rm = TRUE)[1, 1]
  
  return((degraded_km2 / total_km2) * 100)
}

assess_C <- function(severity_raster, criterion_name, indicator_name, thresholds) {
  
  mean_severity <- global(severity_raster, "mean", na.rm = TRUE)[1, 1]
  max_severity  <- global(severity_raster, "max", na.rm = TRUE)[1, 1]
  
  detail <- thresholds %>%
    rowwise() %>%
    mutate(
      Indicator = indicator_name,
      Criterion = criterion_name,
      Extent_percent = calc_extent_percent(severity_raster, Severity_threshold),
      Meets = Extent_percent >= Extent_threshold
    ) %>%
    ungroup()
  
  category <- "LC"
  if (detail$Meets[detail$Category == "VU"]) category <- "VU"
  if (detail$Meets[detail$Category == "EN"]) category <- "EN"
  if (detail$Meets[detail$Category == "CR"]) category <- "CR"
  
  summary <- data.frame(
    Indicator = indicator_name,
    Criterion = criterion_name,
    Mean_Severity_percent = round(mean_severity, 2),
    Max_Severity_percent = round(max_severity, 2),
    CR_Extent_percent = round(detail$Extent_percent[detail$Category == "CR"], 2),
    EN_Extent_percent = round(detail$Extent_percent[detail$Category == "EN"], 2),
    VU_Extent_percent = round(detail$Extent_percent[detail$Category == "VU"], 2),
    Category = category
  )
  
  return(list(summary = summary, detail = detail))
}

# ------------------------------------------------------------------------------
# 3.2. LOAD AND MASK DATA
# ------------------------------------------------------------------------------

message("Loading WTD and ERA5 Layer 4 soil moisture data...")

wtd_obj <- load_time_stack(wtd_dir, "WTD")
sm4_obj <- load_time_stack(era5_dir, "SM4")

wtd_stack <- wtd_obj$raster
years_wtd <- wtd_obj$years

sm4_stack <- sm4_obj$raster
years_sm4 <- sm4_obj$years

# Restrict explicitly to known temporal coverage
wtd_stack <- wtd_stack[[years_wtd >= 1990 & years_wtd <= 2015]]
years_wtd <- years_wtd[years_wtd >= 1990 & years_wtd <= 2015]

sm4_stack <- sm4_stack[[years_sm4 >= 1990 & years_sm4 <= 2025]]
years_sm4 <- years_sm4[years_sm4 >= 1990 & years_sm4 <= 2025]

peat_extent_sf <- st_make_valid(peat_extent_sf)
peat_extent_sf <- st_transform(peat_extent_sf, equal_area_crs)

wtd_ea <- project(wtd_stack, equal_area_crs, method = "bilinear")
sm4_ea <- project(sm4_stack, equal_area_crs, method = "bilinear")

wtd_peat <- crop(wtd_ea, vect(peat_extent_sf), mask = TRUE)
sm4_peat <- crop(sm4_ea, vect(peat_extent_sf), mask = TRUE)

# redlistr ecosystem area check
peat_extent_sp <- as(peat_extent_sf, "Spatial")
ecosystem_area_km2 <- redlistr::getArea(peat_extent_sp)

message(paste0("Ecosystem area from redlistr: ", round(ecosystem_area_km2, 2), " km2"))

# ------------------------------------------------------------------------------
# 3.3. DEFINE IUCN RLE CRITERION C THRESHOLDS
# ------------------------------------------------------------------------------

C_recent_future_thresholds <- data.frame(
  Category = c("CR", "EN", "VU"),
  Severity_threshold = c(80, 50, 30),
  Extent_threshold = c(80, 50, 30)
)

C_historic_thresholds <- data.frame(
  Category = c("CR", "EN", "VU"),
  Severity_threshold = c(90, 70, 50),
  Extent_threshold = c(90, 70, 50)
)

# ------------------------------------------------------------------------------
# 3.4. WTD CRITERION C ASSESSMENT
# ------------------------------------------------------------------------------

message("Assessing Criterion C using WTD, 1990–2015...")

wtd_C1_reference <- make_trend_prediction(wtd_peat, years_wtd, wtd_current_year - 50)
wtd_current      <- make_trend_prediction(wtd_peat, years_wtd, wtd_current_year)
wtd_future       <- make_trend_prediction(wtd_peat, years_wtd, wtd_current_year + future_window)
wtd_historic     <- make_trend_prediction(wtd_peat, years_wtd, wtd_reference_year)

severity_wtd_C1 <- calc_relative_severity(
  reference = wtd_C1_reference,
  observed = wtd_current,
  collapse = collapse_wtd,
  direction = wtd_direction
)

severity_wtd_C2 <- calc_relative_severity(
  reference = wtd_current,
  observed = wtd_future,
  collapse = collapse_wtd,
  direction = wtd_direction
)

severity_wtd_C3 <- calc_relative_severity(
  reference = wtd_historic,
  observed = wtd_current,
  collapse = collapse_wtd,
  direction = wtd_direction
)

WTD_C1 <- assess_C(severity_wtd_C1, "C1", "WTD", C_recent_future_thresholds)
WTD_C2 <- assess_C(severity_wtd_C2, "C2", "WTD", C_recent_future_thresholds)
WTD_C3 <- assess_C(severity_wtd_C3, "C3", "WTD", C_historic_thresholds)

# ------------------------------------------------------------------------------
# 3.5. ERA5 SOIL MOISTURE LAYER 4 CRITERION C ASSESSMENT
# ------------------------------------------------------------------------------

message("Assessing Criterion C using ERA5-Land Soil Moisture Layer 4, 1990–2025...")

sm4_C1_reference <- make_trend_prediction(sm4_peat, years_sm4, sm4_current_year - 50)
sm4_current      <- make_trend_prediction(sm4_peat, years_sm4, sm4_current_year)
sm4_future       <- make_trend_prediction(sm4_peat, years_sm4, sm4_current_year + future_window)
sm4_historic     <- make_trend_prediction(sm4_peat, years_sm4, sm4_reference_year)

severity_sm4_C1 <- calc_relative_severity(
  reference = sm4_C1_reference,
  observed = sm4_current,
  collapse = collapse_sm4,
  direction = sm4_direction
)

severity_sm4_C2 <- calc_relative_severity(
  reference = sm4_current,
  observed = sm4_future,
  collapse = collapse_sm4,
  direction = sm4_direction
)

severity_sm4_C3 <- calc_relative_severity(
  reference = sm4_historic,
  observed = sm4_current,
  collapse = collapse_sm4,
  direction = sm4_direction
)

SM4_C1 <- assess_C(severity_sm4_C1, "C1", "ERA5 Soil Moisture Layer 4", C_recent_future_thresholds)
SM4_C2 <- assess_C(severity_sm4_C2, "C2", "ERA5 Soil Moisture Layer 4", C_recent_future_thresholds)
SM4_C3 <- assess_C(severity_sm4_C3, "C3", "ERA5 Soil Moisture Layer 4", C_historic_thresholds)

# ------------------------------------------------------------------------------
# 3.6. COMBINE RESULTS
# ------------------------------------------------------------------------------

results_C <- bind_rows(
  WTD_C1$summary,
  WTD_C2$summary,
  WTD_C3$summary,
  SM4_C1$summary,
  SM4_C2$summary,
  SM4_C3$summary
)

details_C <- bind_rows(
  WTD_C1$detail,
  WTD_C2$detail,
  WTD_C3$detail,
  SM4_C1$detail,
  SM4_C2$detail,
  SM4_C3$detail
)

category_rank <- c("LC" = 1, "VU" = 2, "EN" = 3, "CR" = 4)
final_C_category <- names(which.max(category_rank[results_C$Category]))

print("=== IUCN RLE CRITERION C SUMMARY ===")
print(results_C)

print("=== IUCN RLE CRITERION C DETAILS ===")
print(details_C)

message(paste0("Final combined Criterion C category: ", final_C_category))

# ------------------------------------------------------------------------------
# 3.7. MEAN TIME-SERIES DATA FOR PLOTTING
# ------------------------------------------------------------------------------

mean_wtd <- global(wtd_peat, "mean", na.rm = TRUE)[, 1]
mean_sm4 <- global(sm4_peat, "mean", na.rm = TRUE)[, 1]

ts_wtd <- data.frame(
  Year = years_wtd,
  Indicator = "WTD",
  Value = mean_wtd,
  Collapse_Threshold = collapse_wtd
)

ts_sm4 <- data.frame(
  Year = years_sm4,
  Indicator = "ERA5 Soil Moisture Layer 4",
  Value = mean_sm4,
  Collapse_Threshold = collapse_sm4
)

ts_all <- bind_rows(ts_wtd, ts_sm4)

# ------------------------------------------------------------------------------
# 3.8. TWO-INDICATOR TIME-SERIES PLOT
# ------------------------------------------------------------------------------

ts_plot <- ggplot(ts_all, aes(x = Year, y = Value, color = Indicator)) +
  geom_point(size = 2) +
  geom_smooth(method = "lm", se = FALSE, linetype = "dashed") +
  geom_hline(
    data = data.frame(
      Indicator = c("WTD", "ERA5 Soil Moisture Layer 4"),
      Collapse_Threshold = c(collapse_wtd, collapse_sm4)
    ),
    aes(yintercept = Collapse_Threshold, color = Indicator),
    linewidth = 0.9,
    linetype = "dotted"
  ) +
  facet_wrap(~ Indicator, scales = "free_y", ncol = 1) +
  labs(
    title = "Abiotic Degradation Indicators for Criterion C",
    subtitle = "WTD: 1990–2015 | ERA5-Land Soil Moisture Layer 4: 1990–2025",
    x = "Year",
    y = "Indicator value",
    color = "Indicator"
  ) +
  theme_bw() +
  theme(
    legend.position = "bottom",
    plot.title = element_text(face = "bold")
  )

print(ts_plot)

# ------------------------------------------------------------------------------
# 3.9. OPTIONAL: SEVERITY MAPS
# ------------------------------------------------------------------------------

plot(project(severity_wtd_C1, "EPSG:4326"), main = "WTD C1 Severity (%)")
plot(project(severity_wtd_C2, "EPSG:4326"), main = "WTD C2 Severity (%)")
plot(project(severity_wtd_C3, "EPSG:4326"), main = "WTD C3 Severity (%)")

plot(project(severity_sm4_C1, "EPSG:4326"), main = "ERA5 SM4 C1 Severity (%)")
plot(project(severity_sm4_C2, "EPSG:4326"), main = "ERA5 SM4 C2 Severity (%)")
plot(project(severity_sm4_C3, "EPSG:4326"), main = "ERA5 SM4 C3 Severity (%)")



#===============================================================================
# 4. Criterion D
#===============================================================================
# ------------------------------------------------------------------------------
# 4.1. LOAD, CROP, AND MASK SPATIAL DATA
# ------------------------------------------------------------------------------
message("Loading and processing JRC TMF Transition Map...")

# Load the single JRC TMF Transition raster
tmf_transition <- rast("C:/iucn/OneDrive - IUCN International Union for Conservation of Nature/iucn/Global_PeatLand_RLE/Indonesia/ForestTrans/ForestTrans.tif")

# Ensure CRS matches, then Crop and Mask to the Maluku Peatland boundary
if (st_crs(peat_plot_sf)$wkt != crs(tmf_transition)) {
  peat_plot_sf <- st_transform(peat_plot_sf, crs(tmf_transition))
}
tmf_peat <- crop(tmf_transition, peat_plot_sf, mask = TRUE)

# ------------------------------------------------------------------------------
# 4.2. EXTRACT EXACT AREA FOR EACH JRC CLASS
# ------------------------------------------------------------------------------
message("Calculating area (km2) for each transition class...")

# terra::expanse() calculates the true geographic area of each pixel value
# This is much faster than exact_extract for a single categorical raster
class_areas <- expanse(tmf_peat, unit = "km", byValue = TRUE)

# Rename columns for easier handling
colnames(class_areas) <- c("layer", "JRC_Class", "Area_km2")

# View the raw extracted areas
print(class_areas)

# ------------------------------------------------------------------------------
# 4.3. MAP CLASSES TO RLE RELATIVE SEVERITY TIERS
# ------------------------------------------------------------------------------

# Create a helper function to safely pull areas (returns 0 if class is missing)
get_area <- function(classes) {
  sum(class_areas$Area_km2[class_areas$JRC_Class %in% classes], na.rm = TRUE)
}

# Total current extent of the ecosystem (excluding NAs/Ocean)
current_total_area <- sum(class_areas$Area_km2, na.rm = TRUE)

# Historical Area (1750) 
# MUST REPLACE with your actual proxy estimate for Sumatra (e.g., 50000 km2)
historical_total_area <- 50000 

# Group areas by Severity Tiers based on RLE assumptions
# >= 80% Severity: Deforested and permanently converted classes
area_sev_80_plus <- get_area(c(41, 42, 43))

# >= 50% Severity: Includes BOTH Degraded classes AND the >=80% classes
# (Because an area that is 100% collapsed is also mathematically >= 50% degraded)
area_sev_50_plus <- get_area(c(20, 30, 50)) + area_sev_80_plus

# >= 30% Severity: Same as 50% in this context, as we have no mild degradation class
area_sev_30_plus <- area_sev_50_plus

# ------------------------------------------------------------------------------
# 4.4. EXTRAPOLATE TIMEFRAMES & CALCULATE EXTENT PERCENTAGES
# ------------------------------------------------------------------------------
message("Calculating RLE Extent percentages across timeframes...")

# The JRC map tracks changes from 1990 to roughly 2024 (34 years of observation)
observed_years <- 34 

# D1 & D2: Extrapolate the 34-year observed area to a 50-year timeframe
# Assumption: The annualized area of transition remains constant.
extrapolate_50yr <- function(area_34yr) {
  (area_34yr / observed_years) * 50
}

# Calculate Extent (%) for each timeframe and severity tier
# Formula: (Degraded Area / Total Baseline Area) * 100

# Criterion D1 (Past 50y) & D2b (Future 50y) use the Current Area as baseline
ext_D1_sev80 <- (extrapolate_50yr(area_sev_80_plus) / current_total_area) * 100
ext_D1_sev50 <- (extrapolate_50yr(area_sev_50_plus) / current_total_area) * 100
ext_D1_sev30 <- (extrapolate_50yr(area_sev_30_plus) / current_total_area) * 100

# Criterion D3 (Since 1750) uses the Historical Area as baseline
# No extrapolation needed; we just use the raw degraded area existing today
ext_D3_sev80 <- (area_sev_80_plus / historical_total_area) * 100
ext_D3_sev50 <- (area_sev_50_plus / historical_total_area) * 100
ext_D3_sev30 <- (area_sev_30_plus / historical_total_area) * 100

# ------------------------------------------------------------------------------
# 4.5. ASSIGN IUCN RLE CATEGORIES
# ------------------------------------------------------------------------------

# Official IUCN Criterion D Matrix function
assign_category_D <- function(ext_80, ext_50, ext_30) {
  if (ext_80 >= 80) return("CR")
  if (ext_80 >= 50 || ext_50 >= 80) return("EN")
  if (ext_80 >= 30 || ext_50 >= 50 || ext_30 >= 80) return("VU")
  return("LC")
}

cat_D1 <- assign_category_D(ext_D1_sev80, ext_D1_sev50, ext_D1_sev30)
cat_D2 <- cat_D1 # Same constant rate applies to future projection
cat_D3 <- assign_category_D(ext_D3_sev80, ext_D3_sev50, ext_D3_sev30)

# Compile Final Results
results_D <- data.frame(
  Criterion = c("D1 (Past 50y)", "D2b (Future 50y)", "D3 (Since 1750)"),
  Timeframe = c("1974-2024", "2024-2074", "1750-2024"),
  Extent_Pct_Sev_80_Plus = round(c(ext_D1_sev80, ext_D1_sev80, ext_D3_sev80), 2),
  Extent_Pct_Sev_50_Plus = round(c(ext_D1_sev50, ext_D1_sev50, ext_D3_sev50), 2),
  Risk_Category = c(cat_D1, cat_D2, cat_D3)
)

print("=== IUCN RLE CRITERION D ASSESSMENT (JRC TMF BIOTIC DISRUPTION) ===")
print(results_D)

# ------------------------------------------------------------------------------
# 4.6. PUBLICATION QUALITY VISUALIZATION (SEVERITY MAP)
# ------------------------------------------------------------------------------
message("Generating Biotic Severity Map...")

# Reclassify the JRC raster to show our Severity Tiers for the map
# Format: c(JRC_Class, Severity_Level)
rs_matrix <- matrix(c(
  10, 0,    # Pristine
  20, 50,   # Degraded
  30, 50,   # Regrowth
  41, 100,  # Deforested
  42, 100,
  43, 100,
  50, 50,   # Ongoing
  60, 100,
  70, 100
), ncol = 2, byrow = TRUE)

rs_map <- classify(tmf_peat, rs_matrix, right = NA)

# Convert to factor for clean categorical mapping in ggplot
rs_map <- as.factor(rs_map)
levels(rs_map) <- data.frame(ID = c(0, 50, 100), 
                             Severity = c("0% (Pristine Forest)", 
                                          ">= 50% (Degraded/Regrowth)", 
                                          ">= 80% (Deforested/Converted)"))

# Plot
ggplot() +
  geom_spatraster(data = rs_map) +
  geom_sf(data = eco_unit, fill = NA, color = "grey", linewidth = 0.1) +
  scale_fill_manual(
    name = "Biotic Disruption Severity",
    values = c("0% (Pristine Forest)" = "#2ca25f", 
               ">= 50% (Degraded/Regrowth)" = "#fec44f", 
               ">= 80% (Deforested/Converted)" = "#de2d26"),
    na.translate = FALSE
  ) +
  labs(title = "Criterion D: Biotic Disruption & Forest Transition",
       subtitle = "Tropical Peat Ecosystem of Sumatra (Data: JRC TMF 1990-Present)",
       x = "Longitude", y = "Latitude") +
  theme_minimal() +
  theme(legend.position = "bottom", plot.title = element_text(face = "bold"))


# ==============================================================================
# 5. Final Summary Sheet
# ==============================================================================

message("Compiling Final IUCN RLE Assessment Table...")

# ------------------------------------------------------------------------------
# 5.1. STANDARDIZE AND COLLECT RESULTS
# ------------------------------------------------------------------------------
# We extract the specific sub-criteria and categories from your previous chunks

# Criterion A
summary_A <- data.frame(
  Criterion_Group = "A. Reduction in Geographic Distribution",
  Sub_Criterion = results_table$Criterion,
  Category = results_table$Risk_Category
)

# Criterion B
summary_B <- data.frame(
  Criterion_Group = "B. Restricted Geographic Distribution",
  Sub_Criterion = results_B$Criterion,
  Category = results_B$Risk_Category
)

# Criterion C
# Note: Results_C has multiple indicators (WTD and ERA5), so we paste them together
summary_C <- data.frame(
  Criterion_Group = "C. Environmental Degradation",
  Sub_Criterion = paste(results_C$Indicator, "-", results_C$Criterion),
  Category = results_C$Category
)

# Criterion D
summary_D <- data.frame(
  Criterion_Group = "D. Disruption of Biotic Processes",
  Sub_Criterion = results_D$Criterion,
  Category = results_D$Risk_Category
)

# Combine into a single master table
final_summary <- bind_rows(summary_A, summary_B, summary_C, summary_D)

# ------------------------------------------------------------------------------
# 2. CALCULATE OVERALL ECOSYSTEM RISK CATEGORY
# ------------------------------------------------------------------------------

# Define the IUCN RLE risk hierarchy from lowest to highest risk
risk_levels <- c("DD", "LC", "NT", "VU", "EN", "CR", "CO")

# Convert character categories to ordered factors to easily find the mathematical maximum
final_summary$Category_Rank <- factor(final_summary$Category, levels = risk_levels, ordered = TRUE)

# Determine the overall category (Excluding 'DD' unless all evaluated criteria are 'DD')
evaluated_cats <- final_summary$Category_Rank[final_summary$Category_Rank != "DD"]

if(length(evaluated_cats) > 0) {
  overall_category <- as.character(max(evaluated_cats, na.rm = TRUE))
} else {
  overall_category <- "DD"
}

# Add the Overall Category as the final row for the table
overall_row <- data.frame(
  Criterion_Group = "OVERALL ASSESSMENT",
  Sub_Criterion = "Highest Assessed Risk Category",
  Category = overall_category,
  Category_Rank = factor(overall_category, levels = risk_levels, ordered = TRUE)
)

final_presentation_df <- bind_rows(final_summary, overall_row) %>%
  select(-Category_Rank) # Remove the ranking column before plotting

# ------------------------------------------------------------------------------
# 3. GENERATE PUBLICATION-READY HTML TABLE
# ------------------------------------------------------------------------------

# Map IUCN Categories to their official hex colors for the final row highlighting
cat_color <- switch(overall_category,
                    "CO" = "#000000", # Black
                    "CR" = "#cc3333", # Red
                    "EN" = "#ff9933", # Orange
                    "VU" = "#ffcc00", # Yellow
                    "NT" = "#ccff66", # Light Green
                    "LC" = "#66cc99", # Green
                    "DD" = "#cccccc") # Grey

# Render the formatted table using kableExtra
final_presentation_df %>%
  select(`Assessment Criterion` = Criterion_Group, 
         `Indicator / Sub-Criterion` = Sub_Criterion, 
         `Risk Category` = Category) %>%
  kable("html", escape = FALSE, align = "llc", 
        caption = "<b style='color:black; font-size:18px;'>Final IUCN Red List of Ecosystems Assessment: Sumatra Peatlands</b>") %>%
  kable_styling(bootstrap_options = c("striped", "hover", "condensed", "responsive"), 
                full_width = FALSE, position = "left", font_size = 14) %>%
  # Make the Overall Result row bold with the official IUCN color background
  row_spec(nrow(final_presentation_df), bold = TRUE, color = ifelse(overall_category %in% c("CR", "CO"), "white", "black"), background = cat_color) %>%
  # Group rows visually by Criterion
  pack_rows("Criterion A", 1, nrow(summary_A), label_row_css = "background-color: #eaebec; color: #333;") %>%
  pack_rows("Criterion B", nrow(summary_A)+1, nrow(summary_A)+nrow(summary_B), label_row_css = "background-color: #eaebec; color: #333;") %>%
  pack_rows("Criterion C", nrow(summary_A)+nrow(summary_B)+1, nrow(summary_A)+nrow(summary_B)+nrow(summary_C), label_row_css = "background-color: #eaebec; color: #333;") %>%
  pack_rows("Criterion D", nrow(summary_A)+nrow(summary_B)+nrow(summary_C)+1, nrow(final_summary), label_row_css = "background-color: #eaebec; color: #333;")



