# locate_permits.R
# Gives every permit a point in EPSG:3776. Permits with coordinates keep
# them; loc_source carries over geocode_permits()'s xy_source
# ("coordinates" or "address"), or "coordinates" when that step was not
# run. Permits still without coordinates get a
# random point inside their own neighbourhood polygon (loc_source
# "neighbourhood"), so recent growth stays on the map while the City's
# geocoding catches up. Permits with neither are dropped with a message.
# A fixed seed places the imputed points identically on every run.

locate_permits <- function(permits, neighbourhoods, seed = 2009, crs = 3776) {
  has_xy <- !is.na(permits$latitude) & !is.na(permits$longitude)
  
  xy_source <- if ("xy_source" %in% names(permits)) permits$xy_source[has_xy] else "coordinates"
  
  located <- permits[has_xy, ] |>
    sf::st_as_sf(coords = c("longitude", "latitude"), crs = 4326, remove = FALSE) |>
    sf::st_transform(crs) |>
    dplyr::mutate(loc_source = xy_source)
  
  nb <- neighbourhoods |>
    sf::st_transform(crs) |>
    dplyr::transmute(neighbourhood_id = as.character(neighbourhood_number))
  
  missing <- permits[!has_xy, ]
  placeable <- missing$neighbourhood_id %in% nb$neighbourhood_id
  dropped <- sum(!placeable)
  missing <- missing[placeable, ]
  
  if (nrow(missing) > 0) {
    counts <- dplyr::count(missing, neighbourhood_id)
    polygons <- sf::st_geometry(nb)[match(counts$neighbourhood_id, nb$neighbourhood_id)]
    points <- withr::with_seed(seed, sf::st_sample(polygons, size = counts$n, exact = TRUE))
    
    missing <- missing[order(match(missing$neighbourhood_id, counts$neighbourhood_id)), ]
    imputed <- sf::st_sf(missing, geometry = points) |>
      dplyr::mutate(loc_source = "neighbourhood")
    located <- rbind(located, imputed[, names(located)])
  }
  
  if (dropped > 0) {
    message(sprintf("locate_permits: %s permits had no coordinates and no known neighbourhood", dropped))
  }
  
  located <- located[, setdiff(names(located), "xy_source")]
  located[order(located$issue_date, located$row_id), ]
}