# fetch_permits.R
# Downloads the City of Edmonton General Building Permits dataset
# (Socrata id 24uj-dj8v) page by page and writes every column as text
# to data/raw/permits.csv. Column types are set in clean_permits.R.
# Request setup lives in socrata.R.

permits_id <- "24uj-dj8v"

fetch_permit_page <- function(offset, limit) {
  body <- soda_request(permits_id, "csv") |>
    httr2::req_url_query(`$limit` = limit, `$offset` = offset, `$order` = ":id") |>
    httr2::req_perform() |>
    httr2::resp_body_string()
  
  readr::read_csv(
    I(body),
    col_types = readr::cols(.default = readr::col_character()),
    progress = FALSE
  )
}

fetch_permits <- function(dest = "data/raw/permits.csv", page_size = 50000) {
  pages <- list()
  offset <- 0
  
  repeat {
    page <- fetch_permit_page(offset, page_size)
    pages[[length(pages) + 1]] <- page
    message(sprintf(
      "permits: %s rows fetched",
      format(offset + nrow(page), big.mark = ",", scientific = FALSE)
    ))
    if (nrow(page) < page_size) break
    offset <- offset + page_size
  }
  
  permits <- dplyr::bind_rows(pages)
  
  dir.create(dirname(dest), recursive = TRUE, showWarnings = FALSE)
  readr::write_csv(permits, dest, na = "")
  dest
}