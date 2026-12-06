# anim_permit_map.R
# Chapter 1 animation: every new building permitted since 2009, month by
# month, on the city outline. A permit flashes large and bright in its
# own month, fades over the next two months, then settles as a small dim
# dot, so the city fills in layer by layer. Frames are drawn with ggplot2
# to PNG (ragg), then encoded to a GIF (gifski) for the README and an MP4
# (av) for the site. The last frame is held so the final state can be read.

permit_trail <- tibble::tibble(
  age = 0:2,
  size = c(1.5, 0.9, 0.55),
  alpha = c(1, 0.65, 0.4)
)

permit_settled <- list(size = 0.35, alpha = 0.5)

permit_frame_size <- list(width = 7, height = 8.5, dpi = 200)

month_start <- function(dates) {
  as.Date(format(dates, "%Y-%m-01"))
}

months_between <- function(from, to) {
  from_lt <- as.POSIXlt(from)
  to_lt <- as.POSIXlt(to)
  (to_lt$year - from_lt$year) * 12L + (to_lt$mon - from_lt$mon)
}

last_complete_month <- function(dates) {
  latest <- max(dates, na.rm = TRUE)
  current <- month_start(latest)
  if (month_start(latest + 1) == current) {
    seq(current, by = "-1 month", length.out = 2)[2]
  } else {
    current
  }
}

permit_frame_data <- function(permits_located, groups = building_groups) {
  keep <- permits_located$is_new_building &
    permits_located$building_group %in% groups &
    !is.na(permits_located$issue_date)
  pts <- permits_located[keep, ]
  xy <- sf::st_coordinates(pts)
  tibble::tibble(
    x = xy[, 1],
    y = xy[, 2],
    building_group = factor(pts$building_group, levels = groups),
    month = month_start(pts$issue_date),
    loc_source = pts$loc_source
  )
}

frame_state <- function(data, current, trail = permit_trail) {
  data$age <- months_between(data$month, current)
  data <- data[data$age >= 0, ]
  data$stage <- ifelse(data$age < nrow(trail), "glow", "settled")
  data
}

base_permit_map <- function(outline, caption) {
  ink <- built_ink$dark
  ggplot2::ggplot() +
    ggplot2::geom_sf(data = outline, fill = ink$land, colour = ink$grid, linewidth = 0.3) +
    scale_colour_building(drop = FALSE) +
    ggplot2::scale_size_identity() +
    ggplot2::scale_alpha_identity() +
    ggplot2::coord_sf(datum = NA, expand = FALSE) +
    ggplot2::labs(caption = caption) +
    theme_built_dark(base_size = 13) +
    ggplot2::theme(
      plot.tag.position = c(0.06, 0.78),
      plot.tag = ggplot2::element_text(colour = ink$text, size = 40, face = "bold", hjust = 0)
    )
}

draw_permit_frame <- function(base, data, current, total) {
  state <- frame_state(data, current)
  settled <- state[state$stage == "settled", ]
  glow <- state[state$stage == "glow", ]
  glow <- glow[order(-glow$age), ]
  glow$size <- permit_trail$size[glow$age + 1]
  glow$alpha <- permit_trail$alpha[glow$age + 1]
  
  base +
    ggplot2::geom_point(
      data = settled,
      ggplot2::aes(x, y, colour = building_group),
      size = permit_settled$size, alpha = permit_settled$alpha, stroke = 0
    ) +
    ggplot2::geom_point(
      data = glow,
      ggplot2::aes(x, y, colour = building_group, size = size, alpha = alpha),
      stroke = 0
    ) +
    ggplot2::labs(
      title = "Edmonton, built",
      subtitle = sprintf(
        "%s  \u00b7  %s new buildings since %s",
        format(current, "%B %Y"),
        format(total, big.mark = ","),
        format(min(data$month), "%B %Y")
      ),
      tag = format(current, "%Y")
    )
}

render_permit_frames <- function(data, outline, dir, caption, size = permit_frame_size) {
  unlink(dir, recursive = TRUE)
  dir.create(dir, recursive = TRUE)
  
  end <- last_complete_month(data$month)
  data <- data[data$month <= end, ]
  months <- seq(min(data$month), end, by = "1 month")
  totals <- cumsum(as.integer(table(factor(data$month, levels = as.character(months)))))
  base <- base_permit_map(outline, caption)
  
  paths <- file.path(dir, sprintf("frame_%04d.png", seq_along(months)))
  for (i in seq_along(months)) {
    p <- draw_permit_frame(base, data, months[i], totals[i])
    ggplot2::ggsave(paths[i], p, width = size$width, height = size$height, dpi = size$dpi,
                    device = ragg::agg_png, bg = built_ink$dark$bg)
    if (i %% 24 == 0) message(sprintf("permit map: %d of %d frames", i, length(months)))
  }
  paths
}

hold_last_frame <- function(paths, fps, hold_seconds) {
  c(paths, rep(paths[length(paths)], round(fps * hold_seconds)))
}

anim_permit_map <- function(permits_located, outline, out_dir = "output",
                            fps = 12, hold_seconds = 3, gif_width = 700) {
  data <- permit_frame_data(permits_located)
  share <- frame_state(data, last_complete_month(data$month))
  last_year <- max(as.integer(format(share$month, "%Y")))
  imputed <- mean(share$loc_source[format(share$month, "%Y") == last_year] == "neighbourhood")
  caption <- paste0(
    "Source: City of Edmonton Open Data, General Building Permits. ",
    "Permits without coordinates are located by address or nearest address on the street, ",
    "or else at random ",
    sprintf("within their neighbourhood (%.0f%% in %d).", 100 * imputed, last_year)
  )
  caption <- paste(strwrap(caption, 80), collapse = "\n")
  
  frames <- render_permit_frames(data, outline, file.path(out_dir, "frames_permit_map"), caption)
  frames <- hold_last_frame(frames, fps, hold_seconds)
  
  gif <- file.path(out_dir, "permit_map.gif")
  mp4 <- file.path(out_dir, "permit_map.mp4")
  gif_height <- round(gif_width * permit_frame_size$height / permit_frame_size$width)
  gifski::gifski(frames, gif, width = gif_width, height = gif_height,
                 delay = 1 / fps, progress = FALSE)
  av::av_encode_video(frames, mp4, framerate = fps, verbose = FALSE)
  c(gif, mp4)
}