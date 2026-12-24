local_entsog_cache_dir <- function() {
  cache_dir <- tempfile("entsog-client-test-")
  dir.create(cache_dir, recursive = TRUE)
  withr::local_options(
    list(creaco2tracker.cache_dir = cache_dir),
    .local_envir = parent.frame()
  )
  cache_dir
}

write_entsog_bundle <- function(
  filepath,
  date = as.Date(c(
    "2022-12-31",
    "2023-01-01",
    "2023-01-02",
    "2023-01-03",
    "2023-01-04"
  )),
  type = c("crossborder", "crossborder", "storage", "transmission", "production"),
  departure_iso2 = c("NL", "NL", "DE", "DE", "NO"),
  destination_iso2 = c("DE", "DE", "DE", "DE", "DE"),
  value_m3 = c(1, 2, 0, 4, 5),
  value_tonne = c(1, 2, 0, 4, 5),
  commodity = "natural_gas"
) {
  arrow::write_parquet(
    tibble(
      date = date,
      type = type,
      commodity = commodity,
      departure_iso2 = departure_iso2,
      destination_iso2 = destination_iso2,
      value_m3 = value_m3,
      value_mwh = value_m3,
      value_tonne = value_tonne
    ),
    filepath
  )
}

local_entsog_download_mock <- function(source_path, calls) {
  local_mocked_bindings(
    .raw_http_download = function(url, query, path, ...) {
      calls$count <- calls$count + 1L
      calls$url <- url
      file.copy(source_path, path, overwrite = TRUE)
      invisible(path)
    },
    .env = parent.frame()
  )
}

test_that("entsog.get_flows filters types, dates, and zero-tonne rows", {
  local_entsog_cache_dir()
  source_path <- tempfile(fileext = ".parquet")
  write_entsog_bundle(source_path)
  calls <- new.env(parent = emptyenv())
  calls$count <- 0L
  local_entsog_download_mock(source_path, calls)

  result <- entsog.get_flows(
    date_from = "2023-01-01",
    date_to = "2023-01-03",
    use_cache = FALSE
  ) %>%
    arrange(.data$date)

  expect_equal(calls$count, 1L)
  expect_match(calls$url, "entsog-based-gas-flows/current/entsog-based-gas-flows\\.parquet$")
  expect_equal(result$date, as.Date("2023-01-01"))
  expect_equal(result$type, "crossborder")
  expect_equal(result$value_m3, 2)
})

test_that("entsog.get_flows rejects a parquet missing required columns", {
  local_entsog_cache_dir()
  source_path <- tempfile(fileext = ".parquet")
  arrow::write_parquet(tibble(date = as.Date("2023-01-01"), value_m3 = 1), source_path)
  calls <- new.env(parent = emptyenv())
  calls$count <- 0L
  local_entsog_download_mock(source_path, calls)

  expect_error(
    entsog.get_flows("2023-01-01", "2023-01-03", use_cache = FALSE),
    "missing required columns"
  )
})

test_that("entsog.get_flows reuses a cache fetched today", {
  cache_dir <- local_entsog_cache_dir()
  source_path <- tempfile(fileext = ".parquet")
  write_entsog_bundle(source_path)
  calls <- new.env(parent = emptyenv())
  calls$count <- 0L
  local_entsog_download_mock(source_path, calls)

  entsog.get_flows("2023-01-01", "2023-01-03")
  entsog.get_flows("2023-01-01", "2023-01-03")

  expect_equal(calls$count, 1L)
  expect_true(file.exists(file.path(cache_dir, ENTSOG_FLOW_PARQUET_CACHE_FILENAME)))
})

test_that("entsog.get_flows refreshes a cache fetched before today", {
  cache_dir <- local_entsog_cache_dir()
  source_path <- tempfile(fileext = ".parquet")
  write_entsog_bundle(source_path)
  calls <- new.env(parent = emptyenv())
  calls$count <- 0L
  local_entsog_download_mock(source_path, calls)

  entsog.get_flows("2023-01-01", "2023-01-03")
  cache_path <- file.path(cache_dir, ENTSOG_FLOW_PARQUET_CACHE_FILENAME)
  Sys.setFileTime(cache_path, Sys.time() - 2 * 24 * 60 * 60)
  entsog.get_flows("2023-01-01", "2023-01-03")

  expect_equal(calls$count, 2L)
})

test_that("gas_data_access_get_entsog_flow still applies source masking", {
  local_entsog_cache_dir()
  source_path <- tempfile(fileext = ".parquet")
  write_entsog_bundle(
    source_path,
    date = as.Date(c("2024-01-01", "2024-01-02", "2024-01-03")),
    type = c("consumption", "storage", "production"),
    departure_iso2 = c("DE", "DE", "DE"),
    destination_iso2 = c("DE", "DE", "DE"),
    value_m3 = c(1, 2, 3),
    value_tonne = c(1, 2, 3)
  )
  calls <- new.env(parent = emptyenv())
  calls$count <- 0L
  local_entsog_download_mock(source_path, calls)

  masked <- gas_data_access_get_entsog_flow(
    years = 2024,
    date_to = "2024-01-03",
    use_cache = FALSE,
    data_masking = list(
      entsog_flow_raw = list(type = c("storage", "production"))
    )
  )

  expect_equal(masked$type, "consumption")
  expect_equal(masked$value_m3, 1)
})

test_that("ENTSOG data must reach within three days of the requested end or today", {
  today <- as.Date("2026-07-29")
  check <- function(latest, date_to = "2026-12-31") {
    .entsog_check_recent_values(tibble(date = as.Date(latest)), date_to, reference_date = today)
  }

  expect_invisible(check(today - 3))
  expect_error(check(today - 4), "no values since 2026-07-26 \\(latest: 2026-07-25\\)")
  expect_error(check(character()), "latest: none")
  expect_invisible(check("2026-01-28", date_to = "2026-01-31"))
  expect_error(check("2025-12-20", date_to = "2025-12-31"), "no values since 2025-12-28")
})

test_that("a stale ENTSOG parquet stops current runs only and is downloaded again", {
  local_entsog_cache_dir()
  source_path <- tempfile(fileext = ".parquet")
  write_bundle_to <- function(latest) {
    write_entsog_bundle(source_path, date = latest - 4:0, type = "crossborder", value_tonne = 1)
  }
  today <- lubridate::today()
  stale <- today - 10
  calls <- new.env(parent = emptyenv())
  calls$count <- 0L
  local_entsog_download_mock(source_path, calls)
  get_flows <- function(date_to) {
    years <- lubridate::year(stale - 4):lubridate::year(today)
    gas_data_access_get_entsog_flow(years = years, date_to = date_to)
  }

  write_bundle_to(stale)
  expect_equal(max(get_flows(stale)$date), stale)
  expect_error(get_flows(today), "ENTSOG flow data has no values since")

  write_bundle_to(today)
  expect_equal(max(get_flows(today)$date), today)
  expect_equal(calls$count, 2L)
})

test_that("get_gas_demand requires ENTSOG data only up to its own end date", {
  local_mocked_bindings(
    gas_data_access_get_entsog_flow = function(date_to, ...) stop("needs data to ", date_to)
  )

  expect_error(
    get_gas_demand(date_to = "2026-01-31", diagnostics_folder = NULL),
    "needs data to 2026-01-31"
  )
})
