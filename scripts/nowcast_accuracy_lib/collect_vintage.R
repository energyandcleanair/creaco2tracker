#!/usr/bin/env Rscript

suppressPackageStartupMessages({
  library(tidyverse)
})

LAYER_CATALOG <- tibble::tibble(
  layer_id = c("unprojected", "projected", "final"),
  artifact_stage = c(
    "get_co2_from_eurostat_cons",
    "project_until_now",
    "final"
  ),
  artifact_prefix = c(
    "50_990_emissions_unprojected",
    "60_990_emissions_projected",
    "99_000_co2"
  ),
  is_published_final = c(FALSE, FALSE, TRUE)
)

usage <- function() {
  cat(paste(
    "Usage:",
    "  collect_vintage.R --output-dir <dir> --vintage-date <YYYY-MM-DD>",
    "    --version <master|pr> --sha <sha>",
    sep = "\n"
  ), "\n")
}

stop_usage <- function(...) {
  message("Error: ", paste(..., collapse = ""))
  usage()
  quit(status = 1)
}

parse_options <- function(args) {
  opts <- list()
  i <- 1
  while (i <= length(args)) {
    arg <- args[[i]]
    if (!startsWith(arg, "--")) {
      stop_usage("unexpected argument: ", arg)
    }
    if (i == length(args)) {
      stop_usage("missing value for option: ", arg)
    }
    name <- gsub("-", "_", sub("^--", "", arg))
    opts[[name]] <- args[[i + 1]]
    i <- i + 2
  }
  opts
}

require_option <- function(opts, name) {
  value <- opts[[name]]
  if (is.null(value) || !nzchar(value)) {
    stop_usage("missing required option --", gsub("_", "-", name))
  }
  value
}

# Keep layer extraction in this script so master vintages do not need PR-only
# package helpers after load_all() of that commit.
find_stage_parquet <- function(artifacts_dir, prefix) {
  exact <- file.path(artifacts_dir, paste0(prefix, ".parquet"))
  if (file.exists(exact)) exact else NA_character_
}

normalise_monthly <- function(data, layer_id = NA_character_) {
  keys <- c("iso2", "date", "fuel", "sector")
  has_value <- "value" %in% names(data)
  has_value_mt <- "value_mt" %in% names(data)
  if (length(setdiff(keys, names(data))) > 0 || (!has_value && !has_value_mt)) {
    return(NULL)
  }
  has_estimate <- "estimate" %in% names(data)
  has_unit <- "unit" %in% names(data)
  tonnes_per_mt <- 1e6
  out <- data %>%
    mutate(
      date = lubridate::floor_date(as.Date(date), "month"),
      iso2 = as.character(iso2),
      fuel = as.character(fuel),
      sector = as.character(sector),
      estimate = if (has_estimate) as.character(estimate) else "central",
      unit = if (has_unit) as.character(unit) else "t",
      value_mt = if (has_value_mt) {
        as.numeric(value_mt)
      } else {
        as.numeric(value) / tonnes_per_mt
      }
    )
  if (has_estimate) {
    out <- filter(out, estimate == "central")
  }
  out <- out %>%
    group_by(iso2, date, fuel, sector) %>%
    summarise(
      value_mt = if (all(is.na(value_mt))) NA_real_ else sum(value_mt, na.rm = TRUE),
      .groups = "drop"
    )
  if (!is.na(layer_id)) {
    out$layer_id <- layer_id
  }
  out
}

write_layer <- function(table, path) {
  if (is.null(table) || nrow(table) == 0) {
    return(invisible(NULL))
  }
  arrow::write_parquet(table, path)
}

run_collect <- function(opts) {
  output_dir <- require_option(opts, "output_dir")
  vintage_date <- as.Date(require_option(opts, "vintage_date"))
  version <- require_option(opts, "version")
  sha <- require_option(opts, "sha")
  if (is.na(vintage_date)) {
    stop("Invalid --vintage-date value.")
  }

  dir.create(output_dir, recursive = TRUE, showWarnings = FALSE)
  cache_dir <- Sys.getenv("CREACO2TRACKER_CACHE_DIR", unset = "cache")
  dir.create(cache_dir, recursive = TRUE, showWarnings = FALSE)
  options(creaco2tracker.cache_dir = cache_dir)

  message("[collect_vintage.R] Loading package at ", sha)
  devtools::load_all(".", quiet = TRUE)
  logger::log_threshold(logger::INFO)

  artifacts_dir <- tempfile("nowcast-vintage-artifacts-")
  dir.create(artifacts_dir, recursive = TRUE)
  on.exit(unlink(artifacts_dir, recursive = TRUE), add = TRUE)
  masking <- data_masking_as_of(
    vintage_date,
    lags = default_source_lags(),
    publication_months = default_source_publication_months()
  )

  get_co2_args <- list(
    downscale_daily = FALSE,
    diagnostics_folder = NULL,
    date_to = vintage_date,
    use_cache = TRUE,
    data_masking = masking
  )
  if ("artifacts_folder" %in% names(formals(get_co2))) {
    get_co2_args$artifacts_folder <- artifacts_dir
  }

  message(
    "[collect_vintage.R] Running get_co2 vintage ", vintage_date,
    " with matching data_masking_as_of() and date_to"
  )
  published <- do.call(get_co2, get_co2_args)
  published_monthly <- normalise_monthly(published, layer_id = "final")
  write_layer(published_monthly, file.path(output_dir, "layer_final.parquet"))

  for (i in seq_len(nrow(LAYER_CATALOG))) {
    row <- LAYER_CATALOG[i, ]
    if (isTRUE(row$is_published_final)) {
      next
    }
    path <- find_stage_parquet(artifacts_dir, row$artifact_prefix)
    table <- if (is.na(path)) {
      NULL
    } else {
      normalise_monthly(arrow::read_parquet(path), layer_id = row$layer_id)
    }
    if (!is.null(table)) {
      write_layer(table, file.path(output_dir, paste0("layer_", row$layer_id, ".parquet")))
    }
  }

  metadata <- list(
    version = version,
    sha = sha,
    vintage_date = as.character(vintage_date),
    date_to = as.character(vintage_date),
    masking = "data_masking_as_of",
    downscale_daily = FALSE
  )
  jsonlite::write_json(
    metadata,
    file.path(output_dir, "metadata.json"),
    auto_unbox = TRUE,
    pretty = TRUE
  )
  output_paths <- list.files(output_dir, recursive = TRUE, include.dirs = TRUE, full.names = TRUE)
  Sys.chmod(c(output_dir, output_paths), mode = "0777")
  message("[collect_vintage.R] Wrote ", output_dir)
}

args <- commandArgs(trailingOnly = TRUE)
if (length(args) < 1) {
  usage()
  quit(status = 1)
}
run_collect(parse_options(args))
