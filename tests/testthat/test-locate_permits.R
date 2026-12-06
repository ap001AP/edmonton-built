# test-locate_permits.R
# Unit tests for locate_permits() on two square neighbourhoods in
# EPSG:3776: real coordinates are kept, missing ones land inside their
# own neighbourhood, unplaceable permits are dropped, and the result is
# the same on every run.

source(testthat::test_path("..", "..", "R", "locate_permits.R"))

square <- function(x0, y0, size = 1000) {
  sf::st_polygon(list(rbind(
    c(x0, y0), c(x0 + size, y0), c(x0 + size, y0 + size), c(x0, y0 + size), c(x0, y0)
  )))
}

nb <- sf::st_sf(
  neighbourhood_number = c("1", "2"),
  geometry = sf::st_sfc(square(33000, 5929000), square(34000, 5929000), crs = 3776)
)

permits <- tibble::tibble(
  row_id = c("a", "b", "c", "d", "e", "f"),
  issue_date = as.Date("2025-01-01") + 0:5,
  neighbourhood_id = c("1", "1", "1", "2", "9", NA),
  latitude = c(53.5, NA, NA, NA, NA, NA),
  longitude = c(-113.5, NA, NA, NA, NA, NA)
)

test_that("permits with coordinates keep them, the rest are placed or dropped", {
  out <- suppressMessages(locate_permits(permits, nb))
  expect_equal(nrow(out), 4L)
  expect_equal(out$row_id, c("a", "b", "c", "d"))
  expect_equal(out$loc_source, c("coordinates", "neighbourhood", "neighbourhood", "neighbourhood"))
  expect_equal(sf::st_crs(out)$epsg, 3776L)
})

test_that("unplaceable permits are reported", {
  expect_message(locate_permits(permits, nb), "2 permits")
})

test_that("imputed points fall inside their own neighbourhood", {
  out <- suppressMessages(locate_permits(permits, nb))
  imputed <- out[out$loc_source == "neighbourhood", ]
  home <- nb[match(imputed$neighbourhood_id, nb$neighbourhood_number), ]
  inside <- sf::st_within(imputed, home, sparse = FALSE)
  expect_true(all(diag(inside)))
})

test_that("real coordinates are transformed, not moved", {
  out <- suppressMessages(locate_permits(permits, nb))
  expected <- sf::st_transform(sf::st_sfc(sf::st_point(c(-113.5, 53.5)), crs = 4326), 3776)
  expect_equal(sf::st_coordinates(out[1, ]), sf::st_coordinates(expected), ignore_attr = TRUE)
})

test_that("the same seed places points identically", {
  a <- suppressMessages(locate_permits(permits, nb, seed = 1))
  b <- suppressMessages(locate_permits(permits, nb, seed = 1))
  expect_equal(sf::st_coordinates(a), sf::st_coordinates(b))
})
