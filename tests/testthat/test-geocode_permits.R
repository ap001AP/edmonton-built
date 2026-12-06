# test-geocode_permits.R
# Unit tests for address parsing, address keys, property point
# summaries, and geocode_permits() filling only missing coordinates.

source(testthat::test_path("..", "..", "R", "geocode_permits.R"))
source(testthat::test_path("..", "..", "R", "fetch_properties.R"))

test_that("permit addresses split into unit, house and street", {
  out <- split_permit_address(c(
    "1845 - CROSSBILL LOOP NW",
    "128, 150 - CASHMAN CRESCENT SW",
    "128, 1 - KINGSWAY GARDEN MALL NW",
    "10931A - 17 AVENUE NW",
    "no house number here",
    NA
  ))
  expect_equal(out$unit, c(NA, "128", "128", NA, NA, NA))
  expect_equal(out$house, c("1845", "150", "1", "10931A", NA, NA))
  expect_equal(out$street, c("CROSSBILL LOOP NW", "CASHMAN CRESCENT SW", "KINGSWAY GARDEN MALL NW",
                             "17 AVENUE NW", NA, NA))
})

test_that("address keys ignore case, extra spaces and leading zeros", {
  expect_equal(
    address_key(c("0876", "876", "876a"), c("abbottsfield  road nw", "ABBOTTSFIELD ROAD NW", " Main St ")),
    c("876|ABBOTTSFIELD ROAD NW", "876|ABBOTTSFIELD ROAD NW", "876A|MAIN ST")
  )
  expect_equal(address_key(c(NA, "1", ""), c("X", NA, "X")), c(NA_character_, NA_character_, NA_character_))
})

test_that("properties sharing an address become one averaged point", {
  raw <- tibble::tibble(
    house_number = c("10", "10", "12", "14"),
    street_name = c("A STREET NW", "A STREET NW", "A STREET NW", "A STREET NW"),
    latitude = c("53.50", "53.52", "53.60", NA),
    longitude = c("-113.50", "-113.52", "-113.60", "-113.6")
  )
  out <- summarise_property_points(raw)
  expect_equal(nrow(out), 2L)
  ten <- out[out$address_key == "10|A STREET NW", ]
  expect_equal(ten$latitude, 53.51)
  expect_equal(ten$n_properties, 2L)
  expect_equal(ten$house_num, 10L)
  expect_equal(ten$street, "A STREET NW")
})

property_fixture <- function() {
  summarise_property_points(tibble::tibble(
    house_number = c("100", "200", "18402", "18460"),
    street_name = c("A STREET NW", "A STREET NW", "72 AVENUE NW", "72 AVENUE NW"),
    latitude = c("53.50", "53.51", "53.60", "53.61"),
    longitude = c("-113.50", "-113.51", "-113.60", "-113.61")
  ))
}

test_that("exact address matches fill only missing coordinates", {
  permits <- tibble::tibble(
    address = c("100 - A STREET NW", "200 - A STREET NW", "7, 200 - A STREET NW"),
    latitude = c(53.1, NA, NA),
    longitude = c(-113.1, NA, NA)
  )
  out <- geocode_permits(permits, property_fixture())
  expect_equal(out$latitude, c(53.1, 53.51, 53.51))
  expect_equal(out$xy_source, c("coordinates", "address", "address"))
})

test_that("a new address takes the nearest house number on the same street", {
  permits <- tibble::tibble(
    address = c("2, 18408 - 72 AVENUE NW", "1, 18448 - 72 AVENUE NW"),
    latitude = c(NA_real_, NA_real_),
    longitude = c(NA_real_, NA_real_)
  )
  out <- geocode_permits(permits, property_fixture())
  expect_equal(out$latitude, c(53.60, 53.61))
  expect_equal(out$xy_source, c("street", "street"))
})

test_that("street matches beyond the gap, or on unknown streets, stay unlocated", {
  permits <- tibble::tibble(
    address = c("450 - A STREET NW", "100 - B STREET NW", "no address"),
    latitude = c(NA_real_, NA_real_, NA_real_),
    longitude = c(NA_real_, NA_real_, NA_real_)
  )
  out <- geocode_permits(permits, property_fixture(), max_gap = 100)
  expect_true(all(is.na(out$latitude)))
  expect_equal(out$xy_source, c(NA_character_, NA_character_, NA_character_))
})