# theme_built.R
# Shared look for every figure: a fixed colour for each mapped building
# group, a light theme for charts, and a dark theme for maps and
# animations. Colours follow the group, never its rank, so filtering a
# figure never repaints a group. Legends wrap to two rows and draw keys
# larger than the map points so small dots stay identifiable.

building_groups <- c(
  "Single-detached",
  "Semi, row and garden suites",
  "Apartments and mixed use",
  "Commercial and institutional"
)

building_colours <- c(
  "Single-detached" = "#338ced",
  "Semi, row and garden suites" = "#00a888",
  "Apartments and mixed use" = "#e76624",
  "Commercial and institutional" = "#9887ef"
)

built_ink <- list(
  light = list(bg = "#ffffff", text = "#1a1a1a", muted = "#666666", grid = "#e7e7e7"),
  dark = list(bg = "#101418", text = "#efefef", muted = "#9c9c9c", grid = "#2a3036", land = "#1a2026")
)

theme_built <- function(base_size = 12, base_family = "") {
  ink <- built_ink$light
  ggplot2::theme_minimal(base_size = base_size, base_family = base_family) +
    ggplot2::theme(
      plot.background = ggplot2::element_rect(fill = ink$bg, colour = NA),
      panel.grid.major = ggplot2::element_line(colour = ink$grid, linewidth = 0.3),
      panel.grid.minor = ggplot2::element_blank(),
      panel.grid.major.x = ggplot2::element_blank(),
      axis.text = ggplot2::element_text(colour = ink$muted),
      axis.title = ggplot2::element_text(colour = ink$muted),
      plot.title = ggplot2::element_text(colour = ink$text, face = "bold", size = base_size * 1.4),
      plot.subtitle = ggplot2::element_text(colour = ink$muted, margin = ggplot2::margin(b = 10)),
      plot.caption = ggplot2::element_text(colour = ink$muted, size = base_size * 0.75, hjust = 0),
      plot.title.position = "plot",
      plot.caption.position = "plot",
      legend.position = "top",
      legend.justification = "left",
      legend.title = ggplot2::element_blank(),
      legend.text = ggplot2::element_text(colour = ink$muted),
      plot.margin = ggplot2::margin(16, 16, 12, 16)
    )
}

theme_built_dark <- function(base_size = 12, base_family = "") {
  ink <- built_ink$dark
  ggplot2::theme_void(base_size = base_size, base_family = base_family) +
    ggplot2::theme(
      plot.background = ggplot2::element_rect(fill = ink$bg, colour = NA),
      panel.background = ggplot2::element_rect(fill = ink$bg, colour = NA),
      plot.title = ggplot2::element_text(colour = ink$text, face = "bold", size = base_size * 1.6),
      plot.subtitle = ggplot2::element_text(colour = ink$muted, margin = ggplot2::margin(b = 8)),
      plot.caption = ggplot2::element_text(colour = ink$muted, size = base_size * 0.75, hjust = 0),
      plot.title.position = "plot",
      plot.caption.position = "plot",
      legend.position = "top",
      legend.justification = "left",
      legend.title = ggplot2::element_blank(),
      legend.text = ggplot2::element_text(colour = ink$muted),
      plot.margin = ggplot2::margin(16, 16, 12, 16)
    )
}

building_legend <- function(nrow = 2) {
  ggplot2::guide_legend(nrow = nrow, override.aes = list(size = 3, alpha = 1))
}

scale_colour_building <- function(..., guide = building_legend()) {
  ggplot2::scale_colour_manual(values = building_colours, breaks = building_groups, guide = guide, ...)
}

scale_fill_building <- function(..., guide = ggplot2::guide_legend(nrow = 2)) {
  ggplot2::scale_fill_manual(values = building_colours, breaks = building_groups, guide = guide, ...)
}
