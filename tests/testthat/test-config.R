repo_root <- normalizePath(file.path("..", ".."), mustWork = TRUE)
source(file.path(repo_root, "R", "data_validation.R"))

test_that("ecosystem identifiers are stable and unique", {
  skip_if_not_installed("yaml")
  config <- yaml::read_yaml(file.path(repo_root, "config", "ecosystem_units", "indonesia.yml"))
  ids <- vapply(config$ecosystem_units, `[[`, character(1), "id")
  expect_invisible(assert_unique_ids(ids, "ecosystem unit id"))
  expect_equal(length(ids), 5L)
})
