# geocode_permits.R
# Fills missing permit coordinates from the City's property address
# points, in two tiers. First an exact match: permit addresses read
# "[UNIT, ]HOUSE - STREET", and both sides reduce to a key of house
# number (leading zeros dropped) and street name (upper case, single
# spaces). Then, for addresses too new to have a property record, the
# nearest existing house number on the same street, accepted only within
# max_gap (Edmonton's grid numbers about 100 per block, so 100 keeps the
# point within roughly a block). Adds xy_source: "coordinates" for the
# City's own permit coordinates, "address" for an exact match, "street"
# for a nearest-number match, NA when still unlocated.

address_key <- function(house, street) {
  house <- toupper(trimws(house))
  house <- sub("^0+(?=[0-9])", "", house, perl = TRUE)
  street <- normalise_street(street)
  ok <- !is.na(house) & nzchar(house) & !is.na(street) & nzchar(street)
  ifelse(ok, paste(house, street, sep = "|"), NA_character_)
}

normalise_street <- function(street) {
  toupper(gsub("\\s+", " ", trimws(street)))
}

house_number <- function(house) {
  suppressWarnings(as.integer(sub("[A-Za-z]$", "", trimws(house))))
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

nearest_on_street <- function(house, street, property_points, max_gap = 100) {
  want_house <- house_number(house)
  want_street <- normalise_street(street)
  by_street <- split(seq_len(nrow(property_points)), property_points$street)
  
  idx <- rep(NA_integer_, length(house))
  for (i in which(!is.na(want_house) & !is.na(want_street))) {
    candidates <- by_street[[want_street[i]]]
    if (is.null(candidates)) next
    gap <- abs(property_points$house_num[candidates] - want_house[i])
    best <- which.min(gap)
    if (length(best) == 1 && gap[best] <= max_gap) idx[i] <- candidates[best]
  }
  idx
}

geocode_permits <- function(permits, property_points, max_gap = 100) {
  parts <- split_permit_address(permits$address)
  key <- address_key(parts$house, parts$street)
  exact <- match(key, property_points$address_key)
  
  had_xy <- !is.na(permits$latitude) & !is.na(permits$longitude)
  by_address <- !had_xy & !is.na(exact)
  
  near <- rep(NA_integer_, nrow(permits))
  todo <- !had_xy & !by_address
  near[todo] <- nearest_on_street(parts$house[todo], parts$street[todo], property_points, max_gap)
  by_street <- !is.na(near)
  
  idx <- ifelse(by_address, exact, near)
  fill <- by_address | by_street
  permits$latitude[fill] <- property_points$latitude[idx[fill]]
  permits$longitude[fill] <- property_points$longitude[idx[fill]]
  permits$xy_source <- dplyr::case_when(
    had_xy ~ "coordinates",
    by_address ~ "address",
    by_street ~ "street",
    .default = NA_character_
  )
  permits
}