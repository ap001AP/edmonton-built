# fetch_permits.R
# Downloads the City of Edmonton General Building Permits dataset
# (Socrata id 24uj-dj8v) to data/raw/permits.csv, every column as text.
# Column types are set in clean_permits.R. Paging lives in socrata.R.

permits_id <- "24uj-dj8v"

fetch_permits <- function(dest = "data/raw/permits.csv") {
  soda_download(permits_id, dest, label = "permits")
}