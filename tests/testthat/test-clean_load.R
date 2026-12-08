# test-clean_load.R
# Unit tests for the AESO load cleaning: only the Edmonton planning
# area is kept, timestamps are read as Mountain Standard Time, hour and
# date fields come from that time, and duplicate or missing hours are
# caught.

source(testthat::test_path("..", "..", "R", "clean_load.R"))

raw_fixture <- function() {
  tibble::tibble(
    DT_MST = as.POSIXct(c("2025-01-01 00:00:00", "2025-01-01 00:00:00", "2025-01-01 01:00:00",
                          "2025-01-01 23:00:00"), tz = "UTC"),
    PLANNING_AREA = c(60, 6, 60, 60),
    Load = c(1300.5, 1024, 1250, 1400),
    ActLoad = c(1340, 1035, 1290, 1450)
  )
}

test_that("only the requested planning area is kept", {
  out <- clean_load_rows(raw_fixture())
  expect_equal(nrow(out), 3L)
  expect_equal(out$load_mw, c(1300.5, 1250, 1400))
  expect_equal(out$actual_load_mw, c(1340, 1290, 1450))
})

test_that("timestamps are Mountain Standard Time, seven hours behind UTC", {
  out <- clean_load_rows(raw_fixture())
  expect_equal(format(out$hour_start[1], "%Y-%m-%d %H:%M", tz = "UTC"), "2025-01-01 07:00")
  expect_equal(out$hour, c(0L, 1L, 23L))
  expect_equal(out$date, as.Date(rep("2025-01-01", 3)))
  expect_equal(out$year, rep(2025L, 3))
  expect_equal(out$month, rep(1L, 3))
})

test_that("timestamps given as text are read the same way", {
  raw <- raw_fixture()
  raw$DT_MST <- format(raw$DT_MST, "%Y-%m-%d %H:%M:%S", tz = "UTC")
  out <- clean_load_rows(raw)
  expect_equal(format(out$hour_start[3], "%Y-%m-%d %H:%M", tz = "UTC"), "2025-01-02 06:00")
})

test_that("a missing column stops with its name", {
  raw <- raw_fixture()
  raw$ActLoad <- NULL
  expect_error(clean_load_rows(raw), "ActLoad")
})

test_that("missing and duplicate hours are counted", {
  hours <- as.POSIXct(c("2025-01-01 00:00", "2025-01-01 01:00", "2025-01-01 01:00", "2025-01-01 04:00"), tz = mst)
  gaps <- hour_gaps(hours)
  expect_equal(gaps$duplicates, 1L)
  expect_equal(gaps$missing, 2L)
})

test_that("reading files stops on duplicate hours and reports missing ones", {
  dir <- withr::local_tempdir()
  a <- file.path(dir, "a.csv")
  b <- file.path(dir, "b.csv")
  readr::write_csv(raw_fixture(), a)
  readr::write_csv(raw_fixture()[1, ], b)
  expect_error(read_load_files(c(a, b)), "duplicate")
  expect_message(read_load_files(a), "21 hours missing")
})
