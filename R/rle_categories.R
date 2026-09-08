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

assign_category_a3 <- function(decline_pct) {
  if (length(decline_pct) != 1L || is.na(decline_pct) || !is.finite(decline_pct)) return("DD")
  if (decline_pct >= 90) return("CR")
  if (decline_pct >= 70) return("EN")
  if (decline_pct >= 50) return("VU")
  "LC"
}

assign_category_c <- function(relative_severity_pct, extent_affected_pct, historical = FALSE) {
  if (any(!is.finite(c(relative_severity_pct, extent_affected_pct)))) return("DD")
  thresholds <- if (historical) c(CR = 90, EN = 70, VU = 50) else c(CR = 80, EN = 50, VU = 30)
  for (category in names(thresholds)) {
    if (relative_severity_pct >= thresholds[[category]] && extent_affected_pct >= thresholds[[category]]) return(category)
  }
  "LC"
}

assign_category_d <- assign_category_c

# B1/B2 numeric thresholds are necessary but not sufficient. The additional
# continuing-decline, threat, or location condition remains a reviewed input.
