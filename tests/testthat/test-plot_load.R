# test-plot_load.R
# Unit tests for the chapter 4 summaries: yearly units count only
# unit-adding permits in range and fill empty years with zero; yearly
# load gives the mean, peak and peak month; the headline numbers are
# computed from those tables.

source(testthat::test_path("..", "..", "R", "theme_built.R"))
source(testthat::test_path("..", "..", "R", "plot_load.R"))

test_that("yearly units count only unit-adding permits in the chosen years", {
  permits <- tibble::tibble(
    year = c(2014L, 2015L, 2015L, 2015L, 2017L),
    adds_units = c(TRUE, TRUE, TRUE, FALSE, TRUE),
    units_added = c(5, 10, 3, 0, 8)
  )
  out <- yearly_units(permits, years = 2015:2017)
  expect_equal(out$year, 2015:2017)
  expect_equal(out$units, c(13, 0, 8))
})

test_that("yearly load gives mean, peak and the month of the peak", {
  load <- tibble::tibble(
    year = c(2015L, 2015L, 2015L, 2016L, 2016L),
    month = c(1L, 7L, 12L, 1L, 8L),
    load_mw = c(1300, 1900, 1400, 1500, 1450)
  )
  out <- yearly_load(load, years = 2015:2016)
  expect_equal(out$mean_mw, c(1533.333, 1475), tolerance = 1e-4)
  expect_equal(out$peak_mw, c(1900, 1500))
  expect_equal(out$peak_month, c(7L, 1L))
  expect_equal(out$hours, c(3L, 2L))
})

test_that("the headline summary is computed from the yearly tables", {
  units <- tibble::tibble(year = 2015:2016, units = c(100, 50))
  load <- tibble::tibble(year = 2015:2016, mean_mw = c(1000, 1010), peak_mw = c(1800, 2100), peak_month = c(7L, 1L))
  s <- growth_vs_load_summary(units, load)
  expect_equal(s$total_units, 150)
  expect_equal(s$mean_change, 0.01)
  expect_equal(s$peak_record, 2100)
  expect_equal(s$peak_record_year, 2016L)
  expect_equal(s$summer_peaks, 1L)
})

test_that("the chart builds", {
  units <- tibble::tibble(year = 2015:2016, units = c(100, 50))
  load <- tibble::tibble(year = 2015:2016, mean_mw = c(1000, 1010), peak_mw = c(1800, 2100), peak_month = c(7L, 1L))
  expect_s3_class(plot_growth_vs_load(units, load), "ggplot")
})
