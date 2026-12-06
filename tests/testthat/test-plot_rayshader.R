# test-plot_rayshader.R
# Tests the two layers the 3D render is built from, without rayshader:
# the height raster keeps each hexagon's value, and the colour texture
# is pixel-aligned with it, so a blue (house) hexagon and an orange
# (apartment) hexagon show their colour at their own raster cells.

source(testthat::test_path("..", "..", "R", "theme_built.R"))
source(testthat::test_path("..", "..", "R", "summarise.R"))
source(testthat::test_path("..", "..", "R", "plot_rayshader.R"))

outline <- sf::st_sf(geometry = sf::st_sfc(
  sf::st_polygon(list(rbind(c(0, 0), c(3000, 0), c(3000, 2000), c(0, 2000), c(0, 0)))),
  crs = 3776
))

hex_fixture <- function() {
  hexes <- hex_grid(outline)
  centres <- sf::st_coordinates(sf::st_centroid(sf::st_geometry(hexes)))
  west <- which.min(centres[, 1] + abs(centres[, 2] - 1000))
  east <- which.max(centres[, 1] - abs(centres[, 2] - 1000))
  hexes$units_total <- 0
  hexes$apartment_share <- NA_real_
  hexes$units_total[c(west, east)] <- c(10, 900)
  hexes$apartment_share[c(west, east)] <- c(0, 1)
  list(hexes = hexes, west = west, east = east, centres = centres)
}

pixel_at <- function(texture, raster, xy) {
  row <- terra::rowFromY(raster, xy[2])
  col <- terra::colFromX(raster, xy[1])
  texture[row, col, 1:3]
}

test_that("the height raster keeps each hexagon's units", {
  f <- hex_fixture()
  r <- hex_raster(f$hexes, "units_total")
  expect_equal(terra::res(r), c(50, 50))
  expect_equal(terra::extract(r, f$centres[f$east, , drop = FALSE])[[1]], 900)
  expect_equal(terra::extract(r, f$centres[f$west, , drop = FALSE])[[1]], 10)
  expect_equal(max(terra::values(r), na.rm = TRUE), 900)
})

test_that("an extent snaps outward to whole cells", {
  snapped <- as.vector(snap_extent(terra::ext(12.5, 1033.2, -7, 2049.9), 50))
  expect_equal(unname(snapped), c(0, 1050, -50, 2050))
})

test_that("the texture has the raster's pixel grid", {
  f <- hex_fixture()
  r <- hex_raster(f$hexes, "units_total")
  tex <- hex_texture(f$hexes, r, tempfile(fileext = ".png"))
  expect_equal(dim(tex)[1:2], c(terra::nrow(r), terra::ncol(r)))
})

test_that("texture colours line up with their hexagons", {
  f <- hex_fixture()
  r <- hex_raster(f$hexes, "units_total")
  tex <- hex_texture(f$hexes, r, tempfile(fileext = ".png"))
  blue <- unname(grDevices::col2rgb(growing_up_palette[["low"]])[, 1] / 255)
  orange <- unname(grDevices::col2rgb(growing_up_palette[["high"]])[, 1] / 255)
  expect_equal(pixel_at(tex, r, f$centres[f$west, ]), blue, tolerance = 0.03)
  expect_equal(pixel_at(tex, r, f$centres[f$east, ]), orange, tolerance = 0.03)
})