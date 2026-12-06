# clean_permits.R
# Turns the raw permit pull into one typed row per permit. Parses dates,
# splits the coded work and building types into code and label, groups
# building types for the map, converts numeric fields, and blanks
# coordinates outside the Edmonton area and occupancy dates that fall
# before the issue date. Missing coordinates stay NA here; they are
# filled from neighbourhood boundaries in a later step.
# clean_permit_rows() is pure and unit-tested; clean_permits() reads the
# raw file and calls it.

edmonton_bbox <- list(lat = c(53.30, 53.80), lon = c(-113.80, -113.20))

accessory_codes <- c("010", "020", "030", "040", "090", "099", "910", "999")

parse_soda_date <- function(x) {
  as.Date(substr(x, 1, 10), format = "%Y-%m-%d")
}

code_prefix <- function(x) {
  hit <- grepl("^\\(\\d+\\)", x)
  ifelse(hit, sub("^\\((\\d+)\\).*$", "\\1", x), NA_character_)
}

label_after_code <- function(x) {
  trimws(sub("^\\(\\d+\\)\\s*", "", x))
}

code_suffix <- function(x) {
  hit <- grepl("\\(\\d+\\)\\s*$", x)
  ifelse(hit, sub("^.*\\((\\d+)\\)\\s*$", "\\1", x), NA_character_)
}

label_before_code <- function(x) {
  trimws(sub("\\s*\\(\\d+\\)\\s*$", "", x))
}

group_building <- function(code, label) {
  dplyr::case_when(
    label == "Backyard House" ~ "Semi, row and garden suites",
    label == "Mixed Use" ~ "Apartments and mixed use",
    code %in% c("110", "115", "130") ~ "Single-detached",
    code %in% c("210", "215", "330", "335") ~ "Semi, row and garden suites",
    code %in% c("310", "315") ~ "Apartments and mixed use",
    code %in% accessory_codes ~ "Accessory",
    !is.na(code) ~ "Commercial and institutional",
    .default = NA_character_
  )
}

to_number <- function(x) {
  suppressWarnings(as.numeric(x))
}

clean_permit_rows <- function(raw) {
  out <- dplyr::transmute(
    raw,
    row_id,
    issue_date = parse_soda_date(issue_date),
    occupancy_date = parse_soda_date(occupancy_granted_date),
    job_category,
    work_code = code_prefix(work_type),
    work_label = label_after_code(work_type),
    building_code = code_suffix(building_type),
    building_label = label_before_code(building_type),
    construction_value = to_number(construction_value),
    floor_area = to_number(floor_area),
    units_added = to_number(units_added),
    address,
    neighbourhood_id = neighbourhood_numberr,
    neighbourhood,
    latitude = to_number(latitude),
    longitude = to_number(longitude)
  )
  
  in_area <- dplyr::between(out$latitude, edmonton_bbox$lat[1], edmonton_bbox$lat[2]) &
    dplyr::between(out$longitude, edmonton_bbox$lon[1], edmonton_bbox$lon[2])
  in_area <- in_area %in% TRUE
  
  out |>
    dplyr::mutate(
      building_group = group_building(building_code, building_label),
      year = as.integer(format(issue_date, "%Y")),
      month = as.Date(format(issue_date, "%Y-%m-01")),
      latitude = dplyr::if_else(in_area, latitude, NA_real_),
      longitude = dplyr::if_else(in_area, longitude, NA_real_),
      occupancy_date = dplyr::if_else(occupancy_date >= issue_date, occupancy_date, as.Date(NA)),
      is_new_building = dplyr::coalesce(work_code == "01" & building_group != "Accessory", FALSE),
      adds_units = dplyr::coalesce(units_added > 0, FALSE)
    ) |>
    dplyr::relocate(year, month, .after = issue_date) |>
    dplyr::relocate(building_group, .after = building_label)
}

clean_permits <- function(raw_path) {
  raw <- readr::read_csv(
    raw_path,
    col_types = readr::cols(.default = readr::col_character()),
    progress = FALSE
  )
  clean_permit_rows(raw)
}