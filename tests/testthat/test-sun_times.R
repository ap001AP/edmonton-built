# test-sun_times.R
# Checks the solar calculation against published Edmonton times for
# December 2026 (sunrise-sunset.org, converted from UTC-6 to UTC-7),
# against textbook cases (an equinox day at the equator, polar day),
# and checks is_dark() at the edges of daylight.

source(testthat::test_path("..", "..", "R", "sun_times.R"))

clock <- function(x) as.numeric(format(x, "%H")) * 3600 + as.numeric(format(x, "%M")) * 60 + as.numeric(format(x, "%S"))
hms <- function(h, m, s) h * 3600 + m * 60 + s

test_that("Edmonton sunrise and sunset match published times within 30 seconds", {
  dates <- as.Date(c("2026-12-01", "2026-12-08", "2026-12-13", "2026-12-21", "2026-12-31"))
  out <- sun_times(dates)
  published_rise <- hms(8, c(27, 37, 42, 48, 50), c(32, 2, 28, 23, 25))
  published_set <- hms(16, c(18, 14, 13, 16, 23), c(19, 44, 58, 0, 57))
  expect_true(all(abs(clock(out$sunrise) - published_rise) <= 30))
  expect_true(all(abs(clock(out$sunset) - published_set) <= 30))
})

test_that("the earliest December sunset is not on the solstice", {
  dates <- seq(as.Date("2026-12-01"), as.Date("2026-12-31"), by = "day")
  out <- sun_times(dates)
  expect_equal(out$date[which.min(clock(out$sunset))], as.Date("2026-12-13"))
  expect_equal(out$date[which.min(out$day_hours)], as.Date("2026-12-21"))
})

test_that("an equinox day at the equator lasts a little over 12 hours", {
  out <- sun_times(as.Date("2026-03-20"), lat = 0, lon = 0, utc_offset = 0)
  expect_equal(out$day_hours, 12.11, tolerance = 0.01)
})

test_that("polar day has no sunrise or sunset", {
  out <- sun_times(as.Date("2026-06-21"), lat = 75)
  expect_true(is.na(out$sunrise))
  expect_true(is.na(out$sunset))
})

test_that("is_dark is true before sunrise and after sunset, false between", {
  tz <- "Etc/GMT+7"
  times <- as.POSIXct(c("2026-12-21 08:30", "2026-12-21 08:50", "2026-12-21 16:15", "2026-12-21 16:17"), tz = tz)
  expect_equal(is_dark(times), c(TRUE, FALSE, FALSE, TRUE))
})
