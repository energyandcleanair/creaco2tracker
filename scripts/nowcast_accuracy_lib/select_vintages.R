#!/usr/bin/env Rscript

suppressPackageStartupMessages({
  library(tidyverse)
})

usage <- function() {
  cat(paste(
    "Usage:",
    "  select_vintages.R --reference-dir <dir> --output <jobs.json>",
    "    [--include-locked true|false]",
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

run_select <- function(opts) {
  reference_dir <- require_option(opts, "reference_dir")
  output <- require_option(opts, "output")
  include_locked <- tolower(opts$include_locked %||% "false") %in% c("1", "true", "yes")

  message("[select_vintages.R] Loading package")
  devtools::load_all(".", quiet = TRUE)

  metadata <- jsonlite::read_json(file.path(reference_dir, "metadata.json"))
  final_months <- readr::read_csv(
    file.path(reference_dir, "final_months.csv"),
    show_col_types = FALSE
  )$date
  selected <- .nowcast_accuracy_select_vintages(
    final_months = final_months,
    as_of = as.Date(metadata$as_of),
    include_locked = include_locked
  )

  jobs <- tidyr::crossing(
    version = c("master", "pr"),
    vintage = as.character(selected$selected)
  )
  payload <- list(
    as_of = as.character(selected$as_of),
    reference_identity = metadata$identity,
    n_eligible = length(selected$eligible),
    n_locked = length(selected$locked),
    n_ci_pool = length(selected$ci_pool),
    n_selected = length(selected$selected),
    selected = as.character(selected$selected),
    locked = as.character(selected$locked),
    holdout_rule = selected$holdout_rule$description,
    jobs = lapply(seq_len(nrow(jobs)), function(i) {
      list(version = jobs$version[[i]], vintage = jobs$vintage[[i]])
    })
  )
  dir.create(dirname(output), recursive = TRUE, showWarnings = FALSE)
  jsonlite::write_json(payload, output, auto_unbox = TRUE, pretty = TRUE)
  assignment_path <- file.path(dirname(output), "holdout_assignment.csv")
  readr::write_csv(selected$assignment, assignment_path)
  message("[select_vintages.R] Wrote ", output)
}

`%||%` <- function(x, y) if (is.null(x)) y else x

args <- commandArgs(trailingOnly = TRUE)
if (length(args) < 1) {
  usage()
  quit(status = 1)
}
run_select(parse_options(args))
