#!/usr/bin/env Rscript

suppressPackageStartupMessages({
  library(tidyverse)
})

usage <- function() {
  cat(paste(
    "Usage:",
    "  collect_sources.R --date-to <YYYY-MM-DD>",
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
  date_to <- as.Date(require_option(opts, "date_to"))
  if (is.na(date_to)) {
    stop("Invalid --date-to value.")
  }

  cache_dir <- Sys.getenv("CREACO2TRACKER_CACHE_DIR", unset = "cache")
  dir.create(file.path(cache_dir, "raw"), recursive = TRUE, showWarnings = FALSE)
  options(creaco2tracker.cache_dir = cache_dir)

  message("[collect_sources.R] Loading package")
  devtools::load_all(".", quiet = TRUE)
  logger::log_threshold(logger::INFO)

  iso2s <- get_eu_iso2s(include_eu = TRUE)
  data_masking <- DATA_MASKING_NONE

  message("[collect_sources.R] Fetching gas demand into ", cache_dir)
  gas_demand <- get_gas_demand(
    iso2s = iso2s,
    date_to = date_to,
    use_cache = TRUE,
    diagnostics_folder = NULL,
    data_masking = data_masking
  )

  message("[collect_sources.R] Fetching power generation")
  pwr_generation <- get_power_generation(
    iso2s = iso2s,
    date_to = date_to,
    use_cache = TRUE,
    diagnostics_folder = NULL,
    data_masking = data_masking
  )

  message("[collect_sources.R] Fetching Eurostat consumption")
  get_eurostat_cons(
    diagnostics_folder = NULL,
    pwr_generation = pwr_generation,
    use_cache = TRUE,
    data_masking = data_masking
  )

  message("[collect_sources.R] Fetching industrial production")
  get_eurostat_indprod(
    use_cache = TRUE,
    diagnostics_folder = NULL,
    data_masking = data_masking
  )

  invisible(gas_demand)
  message("[collect_sources.R] Source cache populated at ", cache_dir)
}

args <- commandArgs(trailingOnly = TRUE)
if (length(args) < 1) {
  usage()
  quit(status = 1)
}
run_collect(parse_options(args))
