ENTSOG_FLOW_PARQUET_URL <- paste0(
  "https://storage.googleapis.com/fossil-shipment-tracker-public/",
  "entsog-based-gas-flows/current/entsog-based-gas-flows.parquet"
)

ENTSOG_FLOW_PARQUET_CACHE_FILENAME <- "entsog_based_gas_flows.parquet"

ENTSOG_FLOW_TYPES <- c(
  "consumption",
  "distribution",
  "storage",
  "crossborder",
  "production"
)

.entsog_flow_parquet_url <- function() {
  option_value <- getOption("creaco2tracker.entsog_parquet_url")
  env_value <- Sys.getenv("CREACO2TRACKER_ENTSOG_PARQUET_URL", unset = "")

  if (!is.null(option_value) && nzchar(option_value)) {
    return(option_value)
  }
  if (nzchar(env_value)) {
    return(env_value)
  }
  ENTSOG_FLOW_PARQUET_URL
}

.entsog_validate_bundle <- function(filepath) {
  .pipeline_input_file(filepath, "entsog", "000_raw.parquet")
  dataset <- arrow::open_dataset(filepath, format = "parquet")
  required_columns <- c(
    "date",
    "type",
    "departure_iso2",
    "destination_iso2",
    "value_m3",
    "value_tonne"
  )
  missing_columns <- setdiff(required_columns, dataset$schema$names)

  if (length(missing_columns) > 0) {
    stop(
      paste0(
        "ENTSOG flow parquet is missing required columns: ",
        paste(missing_columns, collapse = ", ")
      ),
      call. = FALSE
    )
  }

  invisible(filepath)
}

.entsog_download_bundle <- function(filepath, url = .entsog_flow_parquet_url()) {
  .raw_http_download(url, query = list(), path = filepath)
}

# Stops when there are no flows in the `days` days before `date_to`, or before today if earlier.
# The AGSI request ends at the latest ENTSOG date, so its own check misses stale ENTSOG data.
.entsog_check_recent_values <- function(
  data,
  date_to,
  days = 3,
  reference_date = lubridate::today()
) {
  recent_date_from <- min(as.Date(date_to), reference_date) - days

  if (!any(data$date >= recent_date_from)) {
    latest <- if (nrow(data) > 0) as.character(max(data$date)) else "none"
    stop(
      paste0("ENTSOG flow data has no values since ", recent_date_from, " (latest: ", latest, ")."),
      call. = FALSE
    )
  }

  invisible(data)
}

.entsog_query_bundle <- function(filepath, date_from, date_to, types = ENTSOG_FLOW_TYPES) {
  date_from <- as.Date(date_from)
  date_to <- as.Date(date_to)

  # Read the full table first so filtering stays compatible with pyarrow files.
  arrow::read_parquet(filepath) %>%
    filter(
      .data$type %in% types,
      .data$date >= date_from,
      .data$date <= date_to,
      .data$value_tonne != 0
    ) %>%
    mutate(
      date = as.Date(.data$date),
      value_m3 = as.numeric(.data$value_m3),
      value_tonne = as.numeric(.data$value_tonne)
    )
}

# `needed_to` is the last date the caller uses, when the query range runs past it.
entsog.get_flows <- function(
  date_from,
  date_to,
  types = ENTSOG_FLOW_TYPES,
  use_cache = TRUE,
  verbose = FALSE,
  needed_to = date_to
) {
  if (verbose) {
    log_info("Getting ENTSOG flow data from {date_from} to {date_to}")
  }

  bundle_path <- if (use_cache) {
    file.path(
      creaco2tracker_cache_dir(),
      ENTSOG_FLOW_PARQUET_CACHE_FILENAME
    )
  } else {
    file.path(
      tempdir(),
      ENTSOG_FLOW_PARQUET_CACHE_FILENAME
    )
  }

  data <- cache_file_get_or_refresh(
    filepath = bundle_path,
    populate_fun = .entsog_download_bundle,
    consume_fun = function(filepath) {
      .pipeline_input_file(filepath, "entsog", "000_raw.parquet")
      if (!is.null(getOption("creaco2tracker.artifacts")$folder)) {
        .pipeline_snapshot(arrow::read_parquet(filepath), "entsog", "010_decoded")
      }
      .entsog_query_bundle(
        filepath = filepath,
        date_from = date_from,
        date_to = date_to,
        types = types
      )
    },
    use_cache = use_cache,
    is_fresh_fun = cache_file_modified_today,
    validate_fun = .entsog_validate_bundle
  ) %>%
    tibble()

  tryCatch(
    .entsog_check_recent_values(data = data, date_to = needed_to),
    error = function(e) {
      # Drop the stale file so the next call downloads it again.
      unlink(bundle_path)
      stop(e)
    }
  )
  data
}
