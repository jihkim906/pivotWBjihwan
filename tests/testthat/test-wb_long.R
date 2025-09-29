# tests/testthat/test-wb_long.R
test_that("wb_long works on the shipped CSV in inst/extdata", {
  path_dir <- system.file("extdata", package = "pivotWBjihwan")

  out <- wb_long("maternal_mortality.csv",
                 value_name = "maternal_mortality",
                 years = 2000:2019,
                 dir_original = path_dir)

  expect_true(all(c("iso","year","maternal_mortality") %in% names(out)))
  expect_true(is.integer(out$year))
  expect_equal(range(out$year, na.rm = TRUE), c(2000L, 2019L))
  expect_equal(nrow(out), nrow(dplyr::distinct(out, iso, year)))
})
