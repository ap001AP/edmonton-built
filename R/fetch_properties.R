# fetch_properties.R
# Downloads address points from the City of Edmonton Property
# Information (Current Calendar Year) dataset (Socrata id dkk9-cj3x):
# house number, street name and coordinates only. Builds one point per
# normalized address, averaging properties that share an address
# (condo units in one building), with the numeric house number and the
# street kept as columns for nearest-number matching. Used to geocode
# permits by address.

properties_id <- "dkk9-cj3x"

fetch_properties <- function(dest = "data/raw/properties.csv") {
  soda_download(
    properties_id,
    dest,
    select = c("house_number", "street_name", "latitude", "longitude"),
    label = "properties"
  )
}

summarise_property_points <- function(raw) {
  raw |>
    dplyr::transmute(
      address_key = address_key(house_number, street_name),
      latitude = suppressWarnings(as.numeric(latitude)),
      longitude = suppressWarnings(as.numeric(longitude))
    ) |>
    dplyr::filter(!is.na(address_key), !is.na(latitude), !is.na(longitude)) |>
    dplyr::summarise(
      latitude = mean(latitude),
      longitude = mean(longitude),
      n_properties = dplyr::n(),
      .by = address_key
    ) |>
    dplyr::mutate(
      house_num = house_number(sub("\\|.*$", "", address_key)),
      street = sub("^[^|]*\\|", "", address_key)
    )
}

read_property_points <- function(path) {
  raw <- readr::read_csv(
    path,
    col_types = readr::cols(.default = readr::col_character()),
    progress = FALSE
  )
  summarise_property_points(raw)
}