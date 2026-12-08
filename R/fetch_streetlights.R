# fetch_streetlights.R
# Downloads the City of Edmonton LED Streetlight Conversion dataset
# (Socrata id rxke-mcvd): every streetlight with its lamp type,
# wattage, start date and coordinates, to data/raw/streetlights.csv.

streetlights_id <- "rxke-mcvd"

fetch_streetlights <- function(dest = "data/raw/streetlights.csv") {
  soda_download(
    streetlights_id,
    dest,
    select = c("type", "watts", "start_date", "latitude", "longitude"),
    label = "streetlights"
  )
}
