# test-clean_permits.R
# Unit tests for clean_permit_rows() on small hand-built raw tables.
# No network or data files needed. Run from the project root with
# testthat::test_dir("tests/testthat").

source(testthat::test_path("..", "..", "R", "clean_permits.R"))

make_raw <- function(...) {
  base <- list(
    row_id = "r1",
    issue_date = "2020-05-04T00:00:00.000",
    permit_date = "2020-05-04T00:00:00.000",
    year = "2020",
    month_number = "5",
    job_category = "House Combination",
    work_type = "(01) New",
    building_type = "Single Detached House (110)",
    construction_value = "350000",
    floor_area = "2100",
    units_added = "1",
    address = "1 - TEST STREET NW",
    neighbourhood_numberr = "1090",
    neighbourhood = "TEST",
    latitude = "53.5",
    longitude = "-113.5",
    occupancy_granted_date = NA_character_
  )
  overrides <- list(...)
  base[names(overrides)] <- overrides
  tibble::as_tibble(base)
}

test_that("issue date parses and year and month come from it", {
  out <- clean_permit_rows(make_raw(issue_date = "2009-03-23T00:00:00.000"))
  expect_equal(out$issue_date, as.Date("2009-03-23"))
  expect_equal(out$year, 2009L)
  expect_equal(out$month, as.Date("2009-03-01"))
})

test_that("a malformed date becomes NA instead of failing", {
  out <- clean_permit_rows(make_raw(issue_date = c("2020-01-01T00:00:00.000", "not a date")))
  expect_equal(out$issue_date, as.Date(c("2020-01-01", NA)))
})

test_that("work type splits into code and label", {
  out <- clean_permit_rows(make_raw(work_type = c("(01) Building - New", "(99) Demolition", NA)))
  expect_equal(out$work_code, c("01", "99", NA))
  expect_equal(out$work_label, c("Building - New", "Demolition", NA))
})

test_that("building type splits into label and code, including labels with commas", {
  out <- clean_permit_rows(make_raw(
    building_type = c("Storage Buildings, Warehouses (460)", "Detached Garage (010)", NA)
  ))
  expect_equal(out$building_code, c("460", "010", NA))
  expect_equal(out$building_label, c("Storage Buildings, Warehouses", "Detached Garage", NA))
})

test_that("building groups follow the code, with label exceptions for shared codes", {
  types <- c(
    "Single Detached House (110)", "Backyard House (110)", "Row House Condo (335)",
    "Mixed Use (522)", "Office Complex (522)", "Apartment Condos (315)",
    "Detached Garage (010)", "Detached Greenhouse (030)", NA
  )
  out <- clean_permit_rows(make_raw(building_type = types))
  expect_equal(out$building_group, c(
    "Single-detached", "Semi, row and garden suites", "Semi, row and garden suites",
    "Apartments and mixed use", "Commercial and institutional", "Apartments and mixed use",
    "Accessory", "Accessory", NA
  ))
})

test_that("coordinates outside Edmonton are blanked as a pair", {
  out <- clean_permit_rows(make_raw(
    latitude = c("53.5", "0", "53.5", NA),
    longitude = c("-113.5", "-113.5", "-80", NA)
  ))
  expect_equal(out$latitude, c(53.5, NA, NA, NA))
  expect_equal(out$longitude, c(-113.5, NA, NA, NA))
})

test_that("an occupancy date before the issue date is dropped", {
  out <- clean_permit_rows(make_raw(
    issue_date = "2022-06-01T00:00:00.000",
    occupancy_granted_date = c("2023-02-15T00:00:00.000", "2021-01-01T00:00:00.000", NA)
  ))
  expect_equal(out$occupancy_date, as.Date(c("2023-02-15", NA, NA)))
})

test_that("only new, non-accessory buildings count as new buildings", {
  out <- clean_permit_rows(make_raw(
    work_type = c("(01) New", "(01) New", "(03) Interior Alterations", NA),
    building_type = c(
      "Single Detached House (110)", "Detached Garage (010)",
      "Single Detached House (110)", "Single Detached House (110)"
    )
  ))
  expect_equal(out$is_new_building, c(TRUE, FALSE, FALSE, FALSE))
})

test_that("numeric fields convert and bad values become NA", {
  out <- clean_permit_rows(make_raw(units_added = c("8", "0", "abc", "2.5")))
  expect_equal(out$units_added, c(8, 0, NA, 2.5))
  expect_equal(out$adds_units, c(TRUE, FALSE, FALSE, TRUE))
})

test_that("raw-only columns are dropped and the neighbourhood id is renamed", {
  out <- clean_permit_rows(make_raw())
  expect_false(any(c("permit_date", "month_number", "neighbourhood_numberr",
                     "occupancy_granted_date", "work_type", "building_type") %in% names(out)))
  expect_true("neighbourhood_id" %in% names(out))
  expect_equal(nrow(out), 1L)
})