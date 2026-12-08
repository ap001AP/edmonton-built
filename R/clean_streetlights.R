# clean_streetlights.R
# Turns the raw streetlight pull into sf points in EPSG:3776. Lamp type
# becomes "LED", "Sodium" (high-pressure sodium, HPS) or "Other" (metal
# halide, incandescent, mercury vapour). start_date is the date the
# current lamp went in, so for LED lights it is usually the conversion
# date. Dates before 1950 are placeholders and dates after the run date
# are typos (one light is dated 2206); both become NA. Lights
# outside the Edmonton area, or without coordinates, are dropped.

lamp_type <- function(type) {
  type <- toupper(trimws(type))
  dplyr::case_when(
    type == "LED" ~ "LED",
    type == "HPS" ~ "Sodium",
    !is.na(type) & nzchar(type) ~ "Other",
    .default = NA_character_
  )
}

clean_streetlight_rows <- function(raw, bbox = edmonton_bbox, crs = 3776, latest = Sys.Date()) {
  start <- as.Date(substr(raw$start_date, 1, 10), format = "%Y-%m-%d")
  start[!is.na(start) & (start < as.Date("1950-01-01") | start > latest)] <- NA

  lights <- tibble::tibble(
    lamp = lamp_type(raw$type),
    watts = suppressWarnings(as.numeric(raw$watts)),
    start_date = start,
    latitude = suppressWarnings(as.numeric(raw$latitude)),
    longitude = suppressWarnings(as.numeric(raw$longitude))
  )

  in_area <- dplyr::between(lights$latitude, bbox$lat[1], bbox$lat[2]) &
    dplyr::between(lights$longitude, bbox$lon[1], bbox$lon[2])
  lights <- lights[in_area %in% TRUE & !is.na(lights$lamp), ]

  lights |>
    sf::st_as_sf(coords = c("longitude", "latitude"), crs = 4326) |>
    sf::st_transform(crs)
}

clean_streetlights <- function(raw_path) {
  raw <- readr::read_csv(
    raw_path,
    col_types = readr::cols(.default = readr::col_character()),
    progress = FALSE
  )
  clean_streetlight_rows(raw)
}
