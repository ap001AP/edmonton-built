# test-fetch_boundaries.R
# Unit tests for city_outline() on hand-built squares in EPSG:3776:
# hairline gaps between neighbours close, real gaps stay open, and the
# outer edge keeps its area.

source(testthat::test_path("..", "..", "R", "fetch_boundaries.R"))

square <- function(x0, y0, size = 100) {
  sf::st_polygon(list(rbind(
    c(x0, y0), c(x0 + size, y0), c(x0 + size, y0 + size), c(x0, y0 + size), c(x0, y0)
  )))
}

two_squares <- function(gap) {
  sf::st_sf(geometry = sf::st_sfc(square(0, 0), square(100 + gap, 0), crs = 3776))
}

polygon_count <- function(outline) {
  nrow(sf::st_cast(outline, "POLYGON", warn = FALSE))
}

test_that("a hairline gap between neighbours closes into one polygon", {
  out <- city_outline(two_squares(gap = 1))
  expect_equal(polygon_count(out), 1L)
  expect_equal(as.numeric(sf::st_area(out)), 20100, tolerance = 0.01)
})

test_that("a gap wider than the closing distance stays open", {
  out <- city_outline(two_squares(gap = 30))
  expect_equal(polygon_count(out), 2L)
  expect_equal(as.numeric(sf::st_area(out)), 20000, tolerance = 0.01)
})

test_that("the outline keeps the input's coordinate system", {
  out <- city_outline(two_squares(gap = 0))
  expect_equal(sf::st_crs(out)$epsg, 3776L)
})
