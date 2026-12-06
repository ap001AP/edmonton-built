# test-anim_permit_map.R
# Unit tests for the animation's time logic: month arithmetic, dropping
# an incomplete final month, which permits glow or settle in a frame,
# and which permits enter the animation at all.

source(testthat::test_path("..", "..", "R", "theme_built.R"))
source(testthat::test_path("..", "..", "R", "anim_permit_map.R"))

test_that("months between dates count calendar months", {
  expect_equal(months_between(as.Date("2024-11-01"), as.Date("2025-02-01")), 3L)
  expect_equal(months_between(as.Date("2024-03-01"), as.Date("2024-03-01")), 0L)
})

test_that("an incomplete final month is dropped", {
  expect_equal(last_complete_month(as.Date(c("2026-10-15", "2026-12-06"))), as.Date("2026-11-01"))
  expect_equal(last_complete_month(as.Date(c("2026-10-15", "2026-11-30"))), as.Date("2026-11-01"))
})

test_that("a permit glows for three months, then settles, and is hidden before it is issued", {
  data <- tibble::tibble(
    x = 1:5, y = 1:5,
    month = as.Date(c("2024-01-01", "2024-02-01", "2024-03-01", "2024-04-01", "2024-05-01"))
  )
  out <- frame_state(data, as.Date("2024-04-01"))
  expect_equal(out$x, 1:4)
  expect_equal(out$age, c(3L, 2L, 1L, 0L))
  expect_equal(out$stage, c("settled", "glow", "glow", "glow"))
})

test_that("only new buildings in the mapped groups enter the animation", {
  pts <- sf::st_sf(
    issue_date = as.Date(c("2024-01-05", "2024-01-06", "2024-01-07", NA)),
    is_new_building = c(TRUE, FALSE, TRUE, TRUE),
    building_group = c("Single-detached", "Single-detached", "Accessory", "Single-detached"),
    loc_source = "coordinates",
    geometry = sf::st_sfc(lapply(1:4, function(i) sf::st_point(c(i, i))), crs = 3776)
  )
  out <- permit_frame_data(pts)
  expect_equal(nrow(out), 1L)
  expect_equal(out$month, as.Date("2024-01-01"))
  expect_equal(levels(out$building_group), building_groups)
})

test_that("holding the last frame repeats it for the hold time", {
  out <- hold_last_frame(c("a.png", "b.png"), fps = 12, hold_seconds = 0.5)
  expect_equal(out, c("a.png", "b.png", rep("b.png", 6)))
})
