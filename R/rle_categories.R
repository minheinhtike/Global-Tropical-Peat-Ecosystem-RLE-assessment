assign_category_a1_a2 <- function(decline_pct) {
  if (length(decline_pct) != 1L || is.na(decline_pct) || !is.finite(decline_pct)) return("DD")
  if (decline_pct >= 80) return("CR")
  if (decline_pct >= 50) return("EN")
  if (decline_pct >= 30) return("VU")
  "LC"
}

assign_category_b1_numeric <- function(eoo_km2) {
  if (length(eoo_km2) != 1L || is.na(eoo_km2) || !is.finite(eoo_km2)) return("DD")
  if (eoo_km2 <= 2000) return("CR")
  if (eoo_km2 <= 20000) return("EN")
  if (eoo_km2 <= 50000) return("VU")
  "LC"
}

assign_category_b2_numeric <- function(occupied_cells_10km) {
  if (length(occupied_cells_10km) != 1L || is.na(occupied_cells_10km) || !is.finite(occupied_cells_10km)) return("DD")
  if (occupied_cells_10km <= 2) return("CR")
  if (occupied_cells_10km <= 20) return("EN")
  if (occupied_cells_10km <= 50) return("VU")
  "LC"
}

# B1/B2 numeric thresholds are necessary but not sufficient. The additional
# continuing-decline, threat, or location condition remains a reviewed input.
