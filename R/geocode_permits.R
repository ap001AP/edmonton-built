# geocode_permits.R
# Fills missing permit coordinates by matching the permit address to the
# City's property address points. Permit addresses read
# "[UNIT, ]HOUSE - STREET"; both sides reduce to a key of house number
# (leading zeros dropped) and street name (upper case, single spaces).
# Adds xy_source: "coordinates" for the City's own permit coordinates,
# "address" for a property match, NA when still unlocated.

address_key <- function(house, street) {
  house <- toupper(trimws(house))
  house <- sub("^0+(?=[0-9])", "", house, perl = TRUE)
  street <- toupper(gsub("\\s+", " ", trimws(street)))
  ok <- !is.na(house) & nzchar(house) & !is.na(street) & nzchar(street)
  ifelse(ok, paste(house, street, sep = "|"), NA_character_)
}

split_permit_address <- function(address) {
  pattern <- "^\\s*(?:([^,]+),\\s*)?([0-9]+[A-Za-z]?)\\s*-\\s*(.+?)\\s*$"
  parts <- regmatches(address, regexec(pattern, address, perl = TRUE))
  pick <- function(i) vapply(parts, function(p) if (length(p) == 4) p[i] else NA_character_, character(1))
  unit <- pick(2)
  tibble::tibble(
    unit = dplyr::na_if(trimws(unit), ""),
    house = pick(3),
    street = pick(4)
  )
}

geocode_permits <- function(permits, property_points) {
  parts <- split_permit_address(permits$address)
  key <- address_key(parts$house, parts$street)
  idx <- match(key, property_points$address_key)

  had_xy <- !is.na(permits$latitude) & !is.na(permits$longitude)
  fill <- !had_xy & !is.na(idx)

  permits$latitude[fill] <- property_points$latitude[idx[fill]]
  permits$longitude[fill] <- property_points$longitude[idx[fill]]
  permits$xy_source <- dplyr::case_when(
    had_xy ~ "coordinates",
    fill ~ "address",
    .default = NA_character_
  )
  permits
}
