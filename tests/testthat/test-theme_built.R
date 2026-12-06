# test-theme_built.R
# Checks the contract between cleaning and plotting: every non-accessory
# group that clean_permits.R can produce has exactly one colour, and the
# themes build as ggplot2 themes.

source(testthat::test_path("..", "..", "R", "clean_permits.R"))
source(testthat::test_path("..", "..", "R", "theme_built.R"))

test_that("every mapped building group from cleaning has a colour", {
  produced <- unique(group_building(
    code = c("110", "210", "310", "520", "010"),
    label = c("Single Detached House", "Semi-Detached House", "Apartments", "Office Buildings", "Detached Garage")
  ))
  mapped <- setdiff(produced, "Accessory")
  expect_setequal(mapped, building_groups)
  expect_setequal(names(building_colours), building_groups)
})

test_that("group colours are distinct", {
  expect_equal(length(unique(building_colours)), length(building_colours))
})

test_that("both themes build", {
  expect_s3_class(theme_built(), "theme")
  expect_s3_class(theme_built_dark(), "theme")
})
