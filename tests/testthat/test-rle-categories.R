repo_root <- normalizePath(file.path("..", ".."), mustWork = TRUE)
source(file.path(repo_root, "R", "utils.R"))
source(file.path(repo_root, "R", "rle_categories.R"))

test_that("Criterion A thresholds include their boundary values", {
  expect_equal(vapply(c(NA, 29.9, 30, 50, 80), assign_category_a1_a2, character(1)), c("DD", "LC", "VU", "EN", "CR"))
  expect_equal(vapply(c(NA, 49.9, 50, 70, 90), assign_category_A3, character(1)), c("DD", "LC", "VU", "EN", "CR"))
})

test_that("Criterion B numeric screens use 10 km cell counts", {
  expect_equal(vapply(c(2, 20, 50, 51), assign_category_b2_numeric, character(1)), c("CR", "EN", "VU", "LC"))
  expect_equal(vapply(c(2000, 20000, 50000, 50001), assign_category_b1_numeric, character(1)), c("CR", "EN", "VU", "LC"))
})

test_that("category ranking is monotonic", {
  expect_equal(rle_category_rank(c("DD", "LC", "NT", "VU", "EN", "CR", "CO")), 0:6)
})
