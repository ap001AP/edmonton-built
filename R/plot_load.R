# plot_load.R
# Chapter 4 headline chart: housing units permitted each year next to
# the Edmonton planning area's average and peak electricity load, for
# the years both datasets cover in full (2015 to 2025). Two stacked
# panels share the year axis instead of one chart with two y-axes,
# because a second axis can be scaled to make any two series look
# related. Units are gross units permitted, not completed or net of
# demolitions; load is AESO metered grid load (Load), in MW.

load_years <- 2015:2025

yearly_units <- function(permits, years = load_years) {
  permits |>
    dplyr::filter(adds_units, year %in% years, !is.na(units_added)) |>
    dplyr::summarise(units = sum(units_added), .by = year) |>
    dplyr::right_join(tibble::tibble(year = years), by = "year") |>
    dplyr::mutate(units = dplyr::coalesce(units, 0)) |>
    dplyr::arrange(year)
}

yearly_load <- function(load, years = load_years) {
  load |>
    dplyr::filter(year %in% years) |>
    dplyr::summarise(
      mean_mw = mean(load_mw),
      peak_mw = max(load_mw),
      peak_month = month[which.max(load_mw)],
      hours = dplyr::n(),
      .by = year
    ) |>
    dplyr::arrange(year)
}

growth_vs_load_summary <- function(units, load) {
  first <- load$year == min(load$year)
  last <- load$year == max(load$year)
  list(
    total_units = sum(units$units),
    mean_change = load$mean_mw[last] / load$mean_mw[first] - 1,
    peak_record = max(load$peak_mw),
    peak_record_year = load$year[which.max(load$peak_mw)],
    summer_peaks = sum(load$peak_month %in% 6:8)
  )
}

plot_growth_vs_load <- function(units, load) {
  s <- growth_vs_load_summary(units, load)
  panel_homes <- "Housing units permitted"
  panel_load <- "Electricity load, Edmonton planning area (MW)"

  bars <- dplyr::mutate(units, panel = panel_homes)
  lines <- dplyr::bind_rows(
    dplyr::transmute(load, year, value = mean_mw, series = "Average", panel = panel_load),
    dplyr::transmute(load, year, value = peak_mw, series = "Annual peak", panel = panel_load)
  )
  labels <- lines |>
    dplyr::filter(year == max(year)) |>
    dplyr::mutate(label = paste0(series, "\n", format(round(value), big.mark = ","), " MW"))
  panels <- c(panel_homes, panel_load)
  bars$panel <- factor(bars$panel, levels = panels)
  lines$panel <- factor(lines$panel, levels = panels)
  labels$panel <- factor(labels$panel, levels = panels)
  ink <- built_ink$light

  ggplot2::ggplot() +
    ggplot2::geom_col(
      data = bars, ggplot2::aes(year, units),
      fill = building_colours[["Single-detached"]], width = 0.7
    ) +
    ggplot2::geom_line(
      data = lines, ggplot2::aes(year, value, group = series, linetype = series),
      colour = building_colours[["Apartments and mixed use"]], linewidth = 0.9
    ) +
    ggplot2::geom_point(
      data = lines, ggplot2::aes(year, value),
      colour = building_colours[["Apartments and mixed use"]], size = 1.8
    ) +
    ggplot2::geom_text(
      data = labels, ggplot2::aes(year, value, label = label),
      hjust = 0, nudge_x = 0.25, size = 3.2, lineheight = 0.9, colour = ink$muted
    ) +
    ggplot2::facet_wrap(~panel, ncol = 1, scales = "free_y") +
    ggplot2::scale_linetype_manual(values = c("Average" = "solid", "Annual peak" = "22"), guide = "none") +
    ggplot2::scale_x_continuous(breaks = load_years, expand = ggplot2::expansion(add = c(0.5, 1.6))) +
    ggplot2::scale_y_continuous(
      labels = function(x) format(x, big.mark = ",", scientific = FALSE),
      limits = c(0, NA), expand = ggplot2::expansion(mult = c(0, 0.08))
    ) +
    ggplot2::labs(
      title = "More homes, about the same power",
      subtitle = sprintf(
        paste0(
          "Edmonton permitted %s new housing units from %d to %d. Average grid load changed by %+.1f%%.\n",
          "The annual peak is a summer afternoon in %d of %d years; the record, %s MW, was in %d."
        ),
        format(round(s$total_units, -3), big.mark = ","), min(load$year), max(load$year),
        100 * s$mean_change, s$summer_peaks, nrow(load),
        format(round(s$peak_record), big.mark = ","), s$peak_record_year
      ),
      x = NULL, y = NULL,
      caption = paste(
        "Sources: City of Edmonton Open Data, General Building Permits (gross units permitted, not net of",
        "demolitions); AESO Planning Area Load, planning area 60 (metered grid load).",
        sep = "\n"
      )
    ) +
    theme_built() +
    ggplot2::theme(strip.text = ggplot2::element_text(colour = ink$text, face = "bold", hjust = 0))
}

save_growth_vs_load <- function(units, load, path = "output/growth_vs_load.png") {
  p <- plot_growth_vs_load(units, load)
  dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
  ggplot2::ggsave(path, p, width = 9, height = 7.5, dpi = 200, device = ragg::agg_png, bg = "white")
  path
}
