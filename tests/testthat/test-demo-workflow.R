repo_root <- normalizePath(file.path("..", ".."), mustWork = TRUE)
suppressPackageStartupMessages(library(terra))
source(file.path(repo_root, "R", "data_validation.R"))
source(file.path(repo_root, "R", "rle_categories.R"))
source(file.path(repo_root, "R", "rle_workflow.R"))

input_dir <- file.path(repo_root, "demo", "data", "input")
initial <- rast(file.path(input_dir, "extent_1990.tif"))
current <- rast(file.path(input_dir, "extent_2024.tif"))
boundary <- vect(file.path(input_dir, "assessment_boundary.gpkg"))

test_that("bundled input schema and equal-area grid validate", {
  expect_true(compareGeom(initial, current, stopOnError = FALSE))
  expect_false(is.lonlat(initial))
  expect_invisible(assert_projected_metre_crs(initial))
  expect_equal(res(initial), c(1000, 1000))
  expect_true(all(c("ecosystem_id", "ecosystem_name", "data_status") %in% names(boundary)))
  expect_true(all(is.valid(boundary)))
})

test_that("canonical area and decline calculations recover known fixture values", {
  expect_equal(calculate_area_km2(initial), 1940, tolerance = 0.01)
  expect_equal(calculate_area_km2(current), 1422, tolerance = 0.01)
  expect_equal(calculate_percentage_decline(1940, 1422), 26.7010309278, tolerance = 1e-8)
  expect_true(is.na(calculate_percentage_decline(0, 10)))
  expect_equal(assign_category_a1_a2(NA_real_), "DD")
})

test_that("EOO and AOO expose fragmentation at the expected scale", {
  eoo <- calculate_eoo(current)
  aoo <- calculate_aoo(current, boundary, 10000)
  expect_equal(eoo$area_km2, 2523.006935, tolerance = 0.01)
  expect_equal(aoo$occupied_cells, 32L)
  expect_equal(aoo$area_km2, 3200)
})

test_that("severity direction is explicit", {
  expect_equal(calculate_relative_severity(0.7, 0.5, 0.1, "decrease"), 100 / 3, tolerance = 1e-8)
  expect_equal(calculate_relative_severity(10, 14, 20, "increase"), 40)
  expect_true(is.na(calculate_relative_severity(1, 1, 1, "decrease")))
})

test_that("synthesis filters DD and preserves status", {
  rows <- rbind(
    new_result_row("x", "x", "bundled", "A", "A1", category = "VU", method_status = "illustrative", interpretation = "x", source_config = "x"),
    new_result_row("x", "x", "bundled", "C", "C1", category = "DD", method_status = "data_deficient", interpretation = "x", source_config = "x"),
    new_result_row("x", "x", "bundled", "D", "D1", category = "EN", method_status = "illustrative", interpretation = "x", source_config = "x")
  )
  expect_equal(synthesise_categories(rows, "illustrative"), "EN")
  expect_equal(synthesise_categories(rows, "formal"), "DD")
})

test_that("bundled end-to-end outputs match reviewed expectations", {
  old <- setwd(repo_root)
  on.exit(setwd(old), add = TRUE)
  status <- system2(file.path(R.home("bin"), "Rscript"), c("demo/run_demo.R", "--config", "demo/config/bundled.yml"), stdout = FALSE, stderr = FALSE)
  expect_equal(status, 0L)
  actual_results <- read.csv("demo/outputs/bundled/criterion_results.csv", check.names = FALSE)
  expected_results <- read.csv("demo/expected/criterion_results.csv", check.names = FALSE)
  actual_final <- read.csv("demo/outputs/bundled/final_assessment.csv", check.names = FALSE)
  expected_final <- read.csv("demo/expected/final_assessment.csv", check.names = FALSE)
  expect_equal(actual_results, expected_results, tolerance = 1e-8)
  expect_equal(actual_final, expected_final)
})
