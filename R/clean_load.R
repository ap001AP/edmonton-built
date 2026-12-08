# clean_load.R
# Turns the AESO planning-area CSVs into one hourly series for the
# Edmonton planning area (60), which carries about 85% of the AESO's
# Edmonton region load; its boundary is the AESO's, not the city
# limits. Timestamps are DT_MST, Mountain Standard Time all year, so no
# hour repeats or vanishes at daylight-saving changes; each marks the
# start of its hour. Load (metered grid load, MW) is the main measure;
# ActLoad, which adds behind-the-fence generation, is kept alongside.
# Duplicate hours stop the build; missing hours are reported.

mst <- "Etc/GMT+7"

load_columns <- c("DT_MST", "PLANNING_AREA", "Load", "ActLoad")

as_mst <- function(x) {
  if (inherits(x, "POSIXct")) x <- format(x, "%Y-%m-%d %H:%M:%S", tz = "UTC")
  as.POSIXct(x, tz = mst, tryFormats = c("%Y-%m-%d %H:%M:%OS", "%Y-%m-%d %H:%M", "%Y-%m-%d"))
}

clean_load_rows <- function(raw, area = 60) {
  missing <- setdiff(load_columns, names(raw))
  if (length(missing) > 0) {
    stop(sprintf("AESO load file is missing columns: %s", paste(missing, collapse = ", ")), call. = FALSE)
  }

  rows <- raw[raw$PLANNING_AREA == area & !is.na(raw$PLANNING_AREA), ]
  hour_start <- as_mst(rows$DT_MST)
  if (anyNA(hour_start)) stop("AESO load file has timestamps that could not be read", call. = FALSE)

  tibble::tibble(
    hour_start = hour_start,
    date = as.Date(format(hour_start, "%Y-%m-%d", tz = mst)),
    year = as.integer(format(hour_start, "%Y", tz = mst)),
    month = as.integer(format(hour_start, "%m", tz = mst)),
    hour = as.integer(format(hour_start, "%H", tz = mst)),
    load_mw = as.numeric(rows$Load),
    actual_load_mw = as.numeric(rows$ActLoad)
  ) |>
    dplyr::arrange(hour_start)
}

hour_gaps <- function(hour_start) {
  expected <- seq(min(hour_start), max(hour_start), by = "hour")
  list(
    duplicates = sum(duplicated(hour_start)),
    missing = length(setdiff(as.numeric(expected), as.numeric(hour_start)))
  )
}

read_load_files <- function(paths, area = 60) {
  load <- lapply(paths, function(p) {
    raw <- readr::read_csv(p, col_select = dplyr::any_of(load_columns), show_col_types = FALSE, progress = FALSE)
    clean_load_rows(raw, area)
  }) |>
    dplyr::bind_rows() |>
    dplyr::arrange(hour_start)

  gaps <- hour_gaps(load$hour_start)
  if (gaps$duplicates > 0) {
    stop(sprintf("Edmonton load has %d duplicate hours", gaps$duplicates), call. = FALSE)
  }
  if (gaps$missing > 0) {
    message(sprintf("Edmonton load: %d hours missing between first and last record", gaps$missing))
  }
  load
}
