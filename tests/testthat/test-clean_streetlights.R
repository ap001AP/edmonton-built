# test-clean_streetlights.R
# Unit tests for streetlight cleaning: lamp types map to LED, Sodium or
# Other, placeholder dates become NA, wattage converts, and lights
# outside Edmonton or without a location are dropped.

source(testthat::test_path("..", "..", "R", "clean_permits.R"))
source(testthat::test_path("..", "..", "R", "clean_streetlights.R"))

raw_fixture <- function() {
  tibble::tibble(
    type = c("LED", "HPS", "MH", "INC", "led", "LED", "HPS", NA),
    watts = c("38", "150", "100", "69", "55", "abc", "100", "60"),
    start_date = c("2018-06-01T00:00:00.000", "1985-03-01T00:00:00.000", "2004-01-01T00:00:00.000",
                   "1899-12-30T00:00:00.000", "2026-02-28T00:00:00.000", "2011-07-01T00:00:00.000",
                   "1990-01-01T00:00:00.000", "2015-01-01T00:00:00.000"),
    latitude = c("53.5", "53.52", "53.45", "53.55", "53.6", "53.5", "0", "53.5"),
    longitude = c("-113.5", "-113.48", "-113.6", "-113.4", "-113.5", "-113.5", "-113.5", "-113.5")
  )
}

test_that("lamp types map to LED, Sodium or Other", {
  expect_equal(
    lamp_type(c("LED", "led ", "HPS", "MH", "INC", "MV", NA, "")),
    c("LED", "LED", "Sodium", "Other", "Other", "Other", NA, NA)
  )
})

test_that("lights outside Edmonton or with no lamp type are dropped", {
  out <- clean_streetlight_rows(raw_fixture())
  expect_equal(nrow(out), 6L)
  expect_equal(out$lamp, c("LED", "Sodium", "Other", "Other", "LED", "LED"))
  expect_equal(sf::st_crs(out)$epsg, 3776L)
})

test_that("placeholder dates become NA and real dates are kept", {
  out <- clean_streetlight_rows(raw_fixture(), latest = as.Date("2026-12-08"))
  expect_equal(out$start_date, as.Date(c("2018-06-01", "1985-03-01", "2004-01-01", NA, "2026-02-28", "2011-07-01")))
})

test_that("dates after the latest allowed date become NA", {
  raw <- raw_fixture()[1:2, ]
  raw$start_date <- c("2206-05-01T00:00:00.000", "2026-11-30T00:00:00.000")
  out <- clean_streetlight_rows(raw, latest = as.Date("2026-12-08"))
  expect_equal(out$start_date, as.Date(c(NA, "2026-11-30")))
})

test_that("wattage converts and bad values become NA", {
  out <- clean_streetlight_rows(raw_fixture())
  expect_equal(out$watts, c(38, 150, 100, 69, 55, NA))
})
