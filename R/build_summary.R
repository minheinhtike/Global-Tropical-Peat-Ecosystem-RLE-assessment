source(file.path("R", "utils.R"))

collapse_criterion <- function(x) {
  paste(paste0(x$category, " (", x$criterion, ")"), collapse = "; ")
}

run_assessment_summary <- function(output_root = file.path(project_root(), "outputs")) {
  legacy <- read.csv(file.path(project_root(), "data", "legacy_criterion_results.csv"), check.names = FALSE)
  a3 <- read.csv(file.path(output_root, "tables", "criterion_A3_results.csv"), check.names = FALSE)
  c_results <- read.csv(file.path(output_root, "tables", "criterion_C_results.csv"), check.names = FALSE)

  # One formal A3 category per unit; scenarios are sensitivity evidence only.
  a3_formal <- unique(a3[c("ecosystem", "formal_A3_category")])
  names(a3_formal)[2] <- "category"
  a3_formal$criterion <- "A3"
  a3_formal$status <- "GPM2 sensitivity envelope; formal A3 is DD"

  c_formal <- c_results[c("ecosystem", "criterion", "category")]
  c_formal$status <- "No validated reference-collapse model"
  all_results <- rbind(
    legacy[c("ecosystem", "criterion", "category", "status")],
    a3_formal[c("ecosystem", "criterion", "category", "status")],
    c_formal[c("ecosystem", "criterion", "category", "status")]
  )
  write.csv(all_results, file.path(output_root, "tables", "assessment_results.csv"), row.names = FALSE)

  drivers <- c(
    Sumatra = "Severe reduction in geographic distribution and disruption of biotic processes",
    Kalimantan = "Reduction in geographic distribution",
    Maluku = "Restricted geographic distribution",
    Papua = "No criterion reached a threatened threshold",
    `Inland Papua` = "Restricted extent of occurrence (B1; additional condition requires review)"
  )

  ecosystems <- unique(legacy$ecosystem)
  summary <- do.call(rbind, lapply(ecosystems, function(ecosystem) {
    z <- all_results[all_results$ecosystem == ecosystem, ]
    pick <- function(prefix) collapse_criterion(z[grepl(paste0("^", prefix), z$criterion), ])
    ranked <- rle_category_rank(z$category)
    valid <- which(is.finite(ranked) & z$category != "DD")
    overall <- if (!length(valid)) "DD" else z$category[valid[which.max(ranked[valid])]]
    data.frame(
      ecosystem = ecosystem,
      criterion_A = pick("A"),
      criterion_B = pick("B"),
      criterion_C = pick("C"),
      criterion_D = pick("D"),
      overall_category = overall,
      primary_driver = unname(drivers[ecosystem]),
      result_status = "Preliminary: legacy A1/A2/B/D retained; revised A3/C integrated programmatically",
      stringsAsFactors = FALSE
    )
  }))
  write.csv(summary, file.path(output_root, "tables", "assessment_summary.csv"), row.names = FALSE)
  invisible(summary)
}

if (sys.nframe() == 0L) run_assessment_summary()
