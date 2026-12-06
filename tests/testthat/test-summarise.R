# test-summarise.R
# Unit tests for the hex grid and units_by_hex(): every unit-adding
# permit lands in exactly one hexagon, totals and apartment shares are
# right, empty hexagons are kept as zeros, and late permits are cut off.

source(testthat::test_path("..", "..", "R", "summarise.R"))

outline <- sf::st_sf(geometry = sf::st_sfc(
  sf::st_polygon(list(rbind(c(0, 0), c(2000, 0), c(2000, 2000), c(0, 2000), c(0, 0)))),
  crs = 3776
))

permit_points <- function(x, y, units, group, adds = units > 0,
                          dates = rep(as.Date("2024-06-15"), length(x))) {
  sf::st_sf(
    units_added = units,
    adds_units = adds,
    building_group = group,
    issue_date = dates,
    geometry = sf::st_sfc(lapply(seq_along(x), function(i) sf::st_point(c(x[i], y[i]))), crs = 3776)
  )
}

test_that("the hex grid covers the outline with 500 m cells", {
  hexes <- hex_grid(outline)
  expect_true(nrow(hexes) > 10)
  expect_equal(hexes$hex_id, seq_len(nrow(hexes)))
  area <- as.numeric(sf::st_area(hexes[1, ]))
  expect_equal(area, sqrt(3) / 2 * 500^2, tolerance = 0.01)
  expect_true(all(lengths(sf::st_intersects(hexes, outline)) > 0))
})

test_that("units are totalled per hexagon with the apartment share", {
  hexes <- hex_grid(outline)
  pts <- permit_points(
    x = c(1000, 1010, 1020, 300), y = c(1000, 1000, 1000, 300),
    units = c(1, 40, 0, 2),
    group = c("Single-detached", "Apartments and mixed use", "Single-detached", "Semi, row and garden suites")
  )
  out <- units_by_hex(pts, hexes)
  centre <- out[out$units_total == 41, ]
  expect_equal(nrow(centre), 1L)
  expect_equal(centre$units_apartment, 40)
  expect_equal(centre$apartment_share, 40 / 41)
  expect_equal(centre$permits, 2L)
  expect_equal(sum(out$units_total), 43)
})

test_that("hexagons with no units are kept as zeros with no share", {
  hexes <- hex_grid(outline)
  pts <- permit_points(x = 1000, y = 1000, units = 3, group = "Single-detached")
  out <- units_by_hex(pts, hexes)
  expect_equal(nrow(out), nrow(hexes))
  expect_equal(sum(out$units_total == 0), nrow(hexes) - 1L)
  expect_true(all(is.na(out$apartment_share[out$units_total == 0])))
})

test_that("permits after the end month are left out", {
  hexes <- hex_grid(outline)
  pts <- permit_points(
    x = c(1000, 1000), y = c(1000, 1000), units = c(5, 7),
    group = c("Single-detached", "Single-detached"),
    dates = as.Date(c("2026-11-30", "2026-12-02"))
  )
  out <- units_by_hex(pts, hexes, end_month = as.Date("2026-11-01"))
  expect_equal(sum(out$units_total), 5)
})

test_that("a point on a shared edge is counted once", {
  hexes <- hex_grid(outline)
  edge <- sf::st_coordinates(sf::st_cast(sf::st_geometry(hexes)[5], "POINT"))[1, ]
  pts <- permit_points(x = edge[["X"]], y = edge[["Y"]], units = 1, group = "Single-detached")
  out <- units_by_hex(pts, hexes)
  expect_equal(sum(out$units_total), 1)
})
