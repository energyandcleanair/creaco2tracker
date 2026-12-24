#!/usr/bin/env Rscript

suppressPackageStartupMessages({
  library(tidyverse)
})

usage <- function() {
  cat(paste(
    "Usage:",
    "  collect_reference.R --output-dir <dir> --date-to <YYYY-MM-DD> --sha <sha>",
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

run_collect <- function(opts) {
  output_dir <- require_option(opts, "output_dir")
  date_to <- as.Date(require_option(opts, "date_to"))
  sha <- require_option(opts, "sha")
  if (is.na(date_to)) {
    stop("Invalid --date-to value.")
  }

  dir.create(output_dir, recursive = TRUE, showWarnings = FALSE)
  cache_dir <- Sys.getenv("CREACO2TRACKER_CACHE_DIR", unset = "cache")
  dir.create(cache_dir, recursive = TRUE, showWarnings = FALSE)
  options(creaco2tracker.cache_dir = cache_dir)

  message("[collect_reference.R] Loading package at ", sha)
  devtools::load_all(".", quiet = TRUE)
  logger::log_threshold(logger::INFO)

  artifacts_dir <- tempfile("nowcast-reference-artifacts-")
  dir.create(artifacts_dir, recursive = TRUE)
  on.exit(unlink(artifacts_dir, recursive = TRUE), add = TRUE)
  published <- get_co2(
    downscale_daily = FALSE,
    diagnostics_folder = NULL,
    date_to = date_to,
    use_cache = TRUE,
    data_masking = DATA_MASKING_NONE,
    artifacts_folder = artifacts_dir
  )

  layers <- .nowcast_accuracy_collect_layers_from_artifacts(artifacts_dir, published)
  for (layer_id in names(layers)) {
    table <- layers[[layer_id]]
    if (!is.null(table)) {
      arrow::write_parquet(table, file.path(output_dir, paste0("layer_", layer_id, ".parquet")))
    }
  }

  unprojected <- layers$unprojected
  final_layer <- layers$final
  if (is.null(unprojected) || is.null(final_layer)) {
    stop("Fully informed reference is missing unprojected or final layers.")
  }
  final_known <- .nowcast_accuracy_identify_final_months(unprojected, final_layer)
  coverage <- .nowcast_accuracy_coverage_from_final(final_known)
  sources <- c(
    "eurostat_oil_monthly", "eurostat_gas_monthly", "eurostat_solid_monthly",
    "entsoe_power_daily", "ember_power_monthly", "entsog_flow_raw",
    "agsi_storage_daily", "eurostat_indprod", "weather"
  )
  identity <- .nowcast_accuracy_reference_identity(
    as_of = date_to,
    sources = sources,
    final_months = unique(final_known$date),
    coverage = coverage
  )

  metadata <- list(
    as_of = as.character(date_to),
    sha = sha,
    sources = sources,
    identity = identity,
    scored_months_are_final = TRUE,
    n_final_months = length(unique(final_known$date)),
    coverage = coverage,
    downscale_daily = FALSE,
    nowcast_for_scored_months = FALSE
  )
  jsonlite::write_json(
    metadata,
    file.path(output_dir, "metadata.json"),
    auto_unbox = TRUE,
    pretty = TRUE
  )
  arrow::write_parquet(final_known, file.path(output_dir, "final_known.parquet"))
  readr::write_csv(
    tibble(date = sort(unique(final_known$date))),
    file.path(output_dir, "final_months.csv")
  )
  message("[collect_reference.R] Wrote fully informed reference to ", output_dir)
}

args <- commandArgs(trailingOnly = TRUE)
if (length(args) < 1) {
  usage()
  quit(status = 1)
}
run_collect(parse_options(args))
