# permit_lag.R
# Chapter 3: time from permit to occupancy for new ground-oriented homes
# (single-detached; semi, row and garden suites). The City began
# recording occupancy dates in January 2022, so only permits issued from
# then on are used; earlier cohorts are missing their fastest builds.
# Apartments and commercial buildings are excluded because their
# occupancy dates are recorded inconsistently. Buildings without an
# occupancy date are right-censored at the data snapshot date, and
# Kaplan-Meier curves (survival) estimate the share occupied by each
# day since the permit, by building type and issue-year cohort. Semi,
# row and garden suites are split into their own types because their
# mix shifted toward row houses after the January 2024 zoning bylaw, and
# a pooled curve would show that shift as a slowdown. The
# chart stops each curve once fewer than 25 homes remain at risk and
# hides medians whose confidence interval cannot be estimated.

lag_groups <- c("Single-detached", "Semi, row and garden suites")

lag_types <- c("Single-detached", "Semi-detached", "Row house", "Garden suite")

lag_type <- function(building_group, building_label) {
  label <- tolower(building_label)
  dplyr::case_when(
    building_group == "Single-detached" ~ "Single-detached",
    grepl("^backyard house", label) ~ "Garden suite",
    grepl("^row house", label) ~ "Row house",
    grepl("^semi-detached|^duplex", label) ~ "Semi-detached",
    .default = NA_character_
  )
}

occupancy_start <- as.Date("2022-01-01")

snapshot_date <- function(permits) {
  max(c(permits$issue_date, permits$occupancy_date), na.rm = TRUE)
}

lag_cohort <- function(permits, groups = lag_groups, start = occupancy_start,
                       snapshot = snapshot_date(permits)) {
  keep <- permits$is_new_building &
    permits$building_group %in% groups &
    !is.na(permits$issue_date) &
    permits$issue_date >= start &
    permits$issue_date <= snapshot
  kept <- permits[keep, ]
  occupied <- !is.na(kept$occupancy_date)
  end <- kept$occupancy_date
  end[!occupied] <- snapshot
  out <- tibble::tibble(
    row_id = kept$row_id,
    type = factor(lag_type(kept$building_group, kept$building_label), levels = lag_types),
    cohort = factor(kept$year),
    days = as.numeric(end - kept$issue_date),
    occupied = occupied
  )
  out[!is.na(out$type), ]
}

fit_lag <- function(cohort) {
  strata <- split(cohort, list(cohort$type, cohort$cohort), drop = TRUE, sep = "|")
  fits <- lapply(strata, function(d) survival::survfit(survival::Surv(days, occupied) ~ 1, data = d))
  keys <- strsplit(names(fits), "|", fixed = TRUE)
  attr(fits, "type") <- vapply(keys, `[`, character(1), 1)
  attr(fits, "cohort") <- vapply(keys, `[`, character(1), 2)
  fits
}

tidy_lag <- function(fits) {
  types <- attr(fits, "type")
  cohorts <- attr(fits, "cohort")
  curves <- lapply(seq_along(fits), function(i) {
    f <- fits[[i]]
    tibble::tibble(
      type = types[i],
      cohort = cohorts[i],
      days = c(0, f$time),
      n_risk = c(f$n, f$n.risk),
      share_occupied = c(0, 1 - f$surv),
      lower = c(0, 1 - f$upper),
      upper = c(0, 1 - f$lower)
    )
  })
  dplyr::bind_rows(curves) |>
    dplyr::arrange(type, cohort, days)
}

lag_medians <- function(fits) {
  rows <- lapply(seq_along(fits), function(i) {
    table <- summary(fits[[i]])$table
    tibble::tibble(
      type = attr(fits, "type")[i],
      cohort = attr(fits, "cohort")[i],
      permits = unname(table[["records"]]),
      occupied = unname(table[["events"]]),
      median_days = unname(table[["median"]]),
      median_lower = unname(table[["0.95LCL"]]),
      median_upper = unname(table[["0.95UCL"]])
    )
  })
  dplyr::bind_rows(rows)
}

plot_permit_lag <- function(curves, medians, max_months = 30, min_at_risk = 25) {
  days_per_month <- 365.25 / 12
  cohorts <- sort(unique(curves$cohort))
  shades <- grDevices::colorRampPalette(c("#b5d4f4", "#0c447c"))(length(cohorts))
  names(shades) <- cohorts
  
  curves$months <- curves$days / days_per_month
  curves <- curves[curves$months <= max_months & curves$n_risk >= min_at_risk, ]
  if (nrow(curves) == 0) {
    stop(sprintf("No curve has %d or more homes at risk; nothing to plot.", min_at_risk), call. = FALSE)
  }
  curves$type <- factor(curves$type, levels = lag_types)
  medians <- medians[!is.na(medians$median_upper), ]
  medians$months <- medians$median_days / days_per_month
  medians$type <- factor(medians$type, levels = lag_types)
  
  ggplot2::ggplot(curves, ggplot2::aes(months, share_occupied, colour = cohort)) +
    ggplot2::geom_hline(yintercept = 0.5, colour = built_ink$light$grid, linewidth = 0.4) +
    ggplot2::geom_step(linewidth = 0.8) +
    ggplot2::geom_point(
      data = medians,
      ggplot2::aes(x = months, y = 0.5),
      size = 2.4, stroke = 0.8, fill = "white", shape = 21
    ) +
    ggplot2::facet_wrap(~type, ncol = 2) +
    ggplot2::scale_colour_manual(values = shades, name = "Permit issued in") +
    ggplot2::scale_x_continuous(breaks = seq(0, max_months, 6), expand = ggplot2::expansion(c(0, 0.02))) +
    ggplot2::scale_y_continuous(labels = function(x) paste0(round(100 * x), "%"), limits = c(0, 1)) +
    ggplot2::labs(
      title = "From permit to keys",
      subtitle = paste(
        "Share of new homes granted occupancy, by months since the building permit.",
        "Dots mark the median; curves stop when fewer than 25 homes remain.",
        sep = "\n"
      ),
      x = "Months since permit issued",
      y = NULL,
      caption = paste(
        "Source: City of Edmonton Open Data, General Building Permits. Kaplan-Meier estimates;",
        "homes not yet occupied are counted as still waiting. Occupancy dates are recorded from",
        "January 2022, so permits issued before then are excluded.",
        sep = "\n"
      )
    ) +
    theme_built() +
    ggplot2::theme(
      strip.text = ggplot2::element_text(colour = built_ink$light$text, face = "bold", hjust = 0),
      legend.title = ggplot2::element_text(colour = built_ink$light$muted)
    )
}

save_permit_lag <- function(curves, medians, path = "output/permit_lag.png") {
  p <- plot_permit_lag(curves, medians)
  dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
  ggplot2::ggsave(path, p, width = 10, height = 8.5, dpi = 200, device = ragg::agg_png, bg = "white")
  path
}