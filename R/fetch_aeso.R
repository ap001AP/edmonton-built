# fetch_aeso.R
# Downloads the AESO "Planning Area Load - Hourly" files, one ZIP per
# year (2015 to 2025 published), unzips each, and returns the path of
# the one CSV inside. Each CSV holds one row per hour per planning area
# for all of Alberta.

aeso_load_url <- function(year) {
  sprintf(
    "https://www.aeso.ca/assets/Uploads/data-requests/Planning-Area-Load/Planning-Area-Load-Hourly-%d.zip",
    year
  )
}

fetch_aeso_year <- function(year, dir) {
  zip <- file.path(dir, sprintf("Planning-Area-Load-Hourly-%d.zip", year))
  httr2::request(aeso_load_url(year)) |>
    httr2::req_user_agent("edmonton-built (R, httr2)") |>
    httr2::req_retry(max_tries = 5) |>
    httr2::req_timeout(300) |>
    httr2::req_perform(path = zip)

  out <- file.path(dir, as.character(year))
  unlink(out, recursive = TRUE)
  files <- utils::unzip(zip, exdir = out)
  csv <- files[grepl("\\.csv$", files, ignore.case = TRUE)]
  if (length(csv) != 1) {
    stop(sprintf("AESO %d: expected one CSV in the ZIP, found %d", year, length(csv)), call. = FALSE)
  }
  csv
}

fetch_aeso_load <- function(years = 2015:2025, dir = "data/raw/aeso") {
  dir.create(dir, recursive = TRUE, showWarnings = FALSE)
  vapply(years, fetch_aeso_year, character(1), dir = dir)
}
