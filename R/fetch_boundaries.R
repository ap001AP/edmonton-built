# fetch_boundaries.R
# Downloads City of Edmonton neighbourhood boundaries as GeoJSON and
# reads them as an sf layer in EPSG:3776 (NAD83 / Alberta 3TM), so
# distances and areas are in metres. The city outline is the union of
# all neighbourhoods, closed with an outward then inward buffer so the
# hairline gaps between neighbouring polygons do not leave holes.
# The dataset id (65fr-66s6) is passed in from _targets.R.

fetch_neighbourhoods <- function(dataset_id, dest = "data/raw/neighbourhoods.geojson") {
  dir.create(dirname(dest), recursive = TRUE, showWarnings = FALSE)
  soda_request(dataset_id, "geojson") |>
    httr2::req_url_query(`$limit` = 5000) |>
    httr2::req_perform(path = dest)
  dest
}

read_neighbourhoods <- function(path, crs = 3776) {
  sf::read_sf(path) |>
    sf::st_make_valid() |>
    sf::st_transform(crs)
}

city_outline <- function(neighbourhoods, close_m = 5) {
  merged <- sf::st_union(neighbourhoods)
  closed <- sf::st_buffer(sf::st_buffer(merged, close_m), -close_m)
  sf::st_sf(geometry = closed)
}