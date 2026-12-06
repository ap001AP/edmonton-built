# socrata.R
# Shared request builder for the City of Edmonton Socrata API
# (data.edmonton.ca): user agent, retries with backoff, timeout, and the
# optional SOCRATA_APP_TOKEN header from .Renviron.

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
