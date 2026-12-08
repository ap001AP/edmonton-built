# test-permit_lag.R
# Unit tests for chapter 3: which permits enter the cohort, how building
# labels map to types, how waiting times and censoring are computed, and
# that the Kaplan-Meier output matches hand-worked values, including a
# censored record.

source(testthat::test_path("..", "..", "R", "theme_built.R"))
source(testthat::test_path("..", "..", "R", "permit_lag.R"))

make_permits <- function(...) {
  base <- list(
    row_id = "p1",
    issue_date = as.Date("2023-01-01"),
    occupancy_date = as.Date("2023-07-20"),
    year = 2023L,
    is_new_building = TRUE,
    building_group = "Single-detached",
    building_label = "Single Detached House"
  )
  overrides <- list(...)
  base[names(overrides)] <- overrides
  tibble::as_tibble(base)
}

semi_group <- "Semi, row and garden suites"

test_that("building labels map to the four building types", {
  out <- lag_type(
    building_group = c("Single-detached", rep(semi_group, 7), "Apartments and mixed use"),
    building_label = c(
      "Single Detached House", "Backyard House", "Row House", "Row Houses", "Row House Condo",
      "Row House Condos", "Semi-Detached House", "Duplex", "Apartments"
    )
  )
  expect_equal(out, c(
    "Single-detached", "Garden suite", "Row house", "Row house", "Row house",
    "Row house", "Semi-detached", "Semi-detached", NA
  ))
})

test_that("only new ground-oriented homes permitted from 2022 enter the cohort", {
  permits <- make_permits(
    row_id = c("a", "b", "c", "d", "e"),
    issue_date = as.Date(c("2021-12-31", "2022-01-01", "2023-05-01", "2023-05-01", "2023-05-01")),
    year = c(2021L, 2022L, 2023L, 2023L, 2023L),
    is_new_building = c(TRUE, TRUE, TRUE, FALSE, TRUE),
    building_group = c("Single-detached", "Single-detached", semi_group,
                       "Single-detached", "Apartments and mixed use"),
    building_label = c("Single Detached House", "Single Detached House", "Row House",
                       "Single Detached House", "Apartments"),
    occupancy_date = as.Date(NA)
  )
  out <- lag_cohort(permits, snapshot = as.Date("2026-12-01"))
  expect_equal(out$row_id, c("b", "c"))
  expect_equal(as.character(out$type), c("Single-detached", "Row house"))
  expect_equal(levels(out$type), lag_types)
})

test_that("occupied homes count days to occupancy; the rest are censored at the snapshot", {
  permits <- make_permits(
    row_id = c("a", "b"),
    issue_date = as.Date(c("2024-01-01", "2024-01-01")),
    occupancy_date = as.Date(c("2024-08-01", NA)),
    year = 2024L
  )
  out <- lag_cohort(permits, snapshot = as.Date("2024-12-31"))
  expect_equal(out$days, c(213, 365))
  expect_equal(out$occupied, c(TRUE, FALSE))
  expect_equal(as.character(out$cohort), c("2024", "2024"))
})

test_that("the snapshot is the latest date anywhere in the data", {
  permits <- make_permits(
    issue_date = as.Date(c("2026-11-20", "2026-01-01")),
    occupancy_date = as.Date(c(NA, "2026-12-03"))
  )
  expect_equal(snapshot_date(permits), as.Date("2026-12-03"))
})

test_that("Kaplan-Meier output matches hand-worked values with a censored home", {
  cohort <- tibble::tibble(
    row_id = c("a", "b", "c"),
    type = factor("Single-detached", levels = lag_types),
    cohort = factor("2023"),
    days = c(100, 200, 300),
    occupied = c(TRUE, FALSE, TRUE)
  )
  curves <- tidy_lag(fit_lag(cohort))
  expect_equal(curves$days, c(0, 100, 200, 300))
  expect_equal(curves$share_occupied, c(0, 1 / 3, 1 / 3, 1), tolerance = 1e-9)
  expect_equal(curves$type, rep("Single-detached", 4))
  expect_equal(curves$cohort, rep("2023", 4))
  
  medians <- lag_medians(fit_lag(cohort))
  expect_equal(medians$median_days, 300)
  expect_equal(medians$permits, 3)
  expect_equal(medians$occupied, 2)
})

test_that("strata are labelled per building type and cohort", {
  cohort <- tibble::tibble(
    row_id = letters[1:4],
    type = factor(c("Single-detached", "Single-detached", "Row house", "Row house"), levels = lag_types),
    cohort = factor(c("2022", "2023", "2022", "2023")),
    days = c(100, 150, 200, 250),
    occupied = TRUE
  )
  medians <- lag_medians(fit_lag(cohort))
  expect_equal(nrow(medians), 4L)
  expect_setequal(paste(medians$type, medians$cohort), c(
    "Single-detached 2022", "Single-detached 2023", "Row house 2022", "Row house 2023"
  ))
})

test_that("a chart with no curve above the at-risk minimum stops with a clear message", {
  curves <- tibble::tibble(
    type = "Single-detached", cohort = "2023",
    days = c(0, 100), n_risk = c(3, 2), share_occupied = c(0, 0.5), lower = 0, upper = 0
  )
  medians <- tibble::tibble(
    type = "Single-detached", cohort = "2023", permits = 3, occupied = 1,
    median_days = NA_real_, median_lower = NA_real_, median_upper = NA_real_
  )
  expect_error(plot_permit_lag(curves, medians), "25 or more homes")
})