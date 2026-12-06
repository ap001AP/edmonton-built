# fetch_permits.R
# Downloads the City of Edmonton General Building Permits dataset
# (Socrata id 24uj-dj8v) through the SODA API, page by page, and writes
# every column as text to data/raw/permits.csv. Column types are set in
# clean_permits.R. Sends SOCRATA_APP_TOKEN from .Renviron when present.

permits_url <- "https://data.edmonton.ca/resource/24uj-dj8v.csv"

fetch_permit_page <- function(offset, limit, token = Sys.getenv("SOCRATA_APP_TOKEN")) {
  req <- httr2::request(permits_url) |>
    httr2::req_url_query(`$limit` = limit, `$offset` = offset, `$order` = ":id") |>
    httr2::req_user_agent("edmonton-built (R, httr2)") |>
    httr2::req_retry(max_tries = 5) |>
    httr2::req_timeout(120)

  if (nzchar(token)) {
    req <- httr2::req_headers(req, `X-App-Token` = token)
  }

  body <- req |>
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
    message(sprintf("permits: %s rows fetched", format(offset + nrow(page), big.mark = ",", scientific = FALSE)))
    if (nrow(page) < page_size) break
    offset <- offset + page_size
  }

  permits <- dplyr::bind_rows(pages)

  dir.create(dirname(dest), recursive = TRUE, showWarnings = FALSE)
  readr::write_csv(permits, dest, na = "")
  dest
}
