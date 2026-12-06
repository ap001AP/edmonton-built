# socrata.R
# Shared access to the City of Edmonton Socrata API (data.edmonton.ca):
# a request builder (user agent, retries with backoff, timeout, optional
# SOCRATA_APP_TOKEN from .Renviron) and a paged CSV download that reads
# every column as text and writes one file.

soda_base <- "https://data.edmonton.ca/resource"

soda_request <- function(dataset_id, format = "csv", token = Sys.getenv("SOCRATA_APP_TOKEN")) {
  req <- httr2::request(sprintf("%s/%s.%s", soda_base, dataset_id, format)) |>
    httr2::req_user_agent("edmonton-built (R, httr2)") |>
    httr2::req_retry(max_tries = 5) |>
    httr2::req_timeout(120)
  
  if (nzchar(token)) {
    req <- httr2::req_headers(req, `X-App-Token` = token)
  }
  req
}

soda_page <- function(dataset_id, offset, limit, select = NULL) {
  req <- soda_request(dataset_id, "csv") |>
    httr2::req_url_query(`$limit` = limit, `$offset` = offset, `$order` = ":id")
  
  if (!is.null(select)) {
    req <- httr2::req_url_query(req, `$select` = paste(select, collapse = ","))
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

soda_download <- function(dataset_id, dest, select = NULL, page_size = 50000, label = dataset_id) {
  pages <- list()
  offset <- 0
  
  repeat {
    page <- soda_page(dataset_id, offset, page_size, select)
    pages[[length(pages) + 1]] <- page
    message(sprintf(
      "%s: %s rows fetched",
      label,
      format(offset + nrow(page), big.mark = ",", scientific = FALSE)
    ))
    if (nrow(page) < page_size) break
    offset <- offset + page_size
  }
  
  dir.create(dirname(dest), recursive = TRUE, showWarnings = FALSE)
  readr::write_csv(dplyr::bind_rows(pages), dest, na = "")
  dest
}