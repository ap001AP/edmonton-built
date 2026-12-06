# summarise.R
# Chapter 2 data: housing units added per 500 m hexagon. Builds a hex
# grid over the city outline (cellsize is the distance between opposite
# edges, about 0.22 km2 per cell), assigns each permit that adds units to
# one hexagon, and totals gross units added (demolitions are not netted
# off), apartment units, and the apartment share. Permits after the last
# complete month are left out so totals match the animation.

hex_grid <- function(outline, cellsize = 500) {
  cells <- sf::st_make_grid(outline, cellsize = cellsize, square = FALSE)
  keep <- lengths(sf::st_intersects(cells, outline)) > 0
  sf::st_sf(hex_id = seq_len(sum(keep)), geometry = cells[keep])
}

first_hit <- function(hits) {
  vapply(hits, function(i) if (length(i) > 0) i[1] else NA_integer_, integer(1))
}

units_by_hex <- function(permits_located, hexes, end_month = NULL) {
  pts <- permits_located[
    permits_located$adds_units & !is.na(permits_located$units_added) &
      !is.na(permits_located$issue_date),
  ]
  if (!is.null(end_month)) {
    pts <- pts[pts$issue_date < seq(end_month, by = "1 month", length.out = 2)[2], ]
  }

  hex_index <- first_hit(sf::st_intersects(pts, hexes))
  counted <- sf::st_drop_geometry(pts)
  counted$hex_id <- hexes$hex_id[hex_index]
  counted <- counted[!is.na(counted$hex_id), ]

  totals <- counted |>
    dplyr::summarise(
      units_total = sum(units_added),
      units_apartment = sum(units_added[building_group %in% "Apartments and mixed use"]),
      permits = dplyr::n(),
      .by = hex_id
    )

  out <- dplyr::left_join(hexes, totals, by = "hex_id")
  out$units_total[is.na(out$units_total)] <- 0
  out$units_apartment[is.na(out$units_apartment)] <- 0
  out$permits[is.na(out$permits)] <- 0L
  out$apartment_share <- ifelse(out$units_total > 0, out$units_apartment / out$units_total, NA_real_)
  out
}
