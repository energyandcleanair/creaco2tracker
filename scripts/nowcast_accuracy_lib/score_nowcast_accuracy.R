#!/usr/bin/env Rscript

suppressPackageStartupMessages({
  library(tidyverse)
})

usage <- function() {
  cat(paste(
    "Usage:",
    "  score_nowcast_accuracy.R --output-dir <dir> --reference-dir <dir>",
    "    --vintages-root <dir> --external-dir <dir>",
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

read_layer <- function(vintage_dir, layer_id) {
  path <- file.path(vintage_dir, paste0("layer_", layer_id, ".parquet"))
  if (!file.exists(path)) {
    return(NULL)
  }
  arrow::read_parquet(path)
}

run_score <- function(opts) {
  output_dir <- require_option(opts, "output_dir")
  reference_dir <- require_option(opts, "reference_dir")
  vintages_root <- require_option(opts, "vintages_root")
  external_dir <- opts$external_dir

  message("[score_nowcast_accuracy.R] Loading package")
  devtools::load_all(".", quiet = TRUE)

  reference_meta <- jsonlite::read_json(file.path(reference_dir, "metadata.json"))
  reference_final <- arrow::read_parquet(file.path(reference_dir, "final_known.parquet"))
  reference_layers <- list()
  catalog <- nowcast_accuracy_layer_catalog()
  for (layer_id in catalog$layer_id) {
    path <- file.path(reference_dir, paste0("layer_", layer_id, ".parquet"))
    if (file.exists(path)) {
      reference_layers[[layer_id]] <- arrow::read_parquet(path)
    }
  }

  vintage_dirs <- list.dirs(vintages_root, recursive = FALSE, full.names = TRUE)
  score_rows <- lapply(vintage_dirs, function(vintage_dir) {
    meta_path <- file.path(vintage_dir, "metadata.json")
    if (!file.exists(meta_path)) {
      return(NULL)
    }
    meta <- jsonlite::read_json(meta_path)
    vintage_date <- as.Date(meta$vintage_date)
    version <- meta$version
    published <- read_layer(vintage_dir, "final")
    unprojected <- read_layer(vintage_dir, "unprojected")
    if (is.null(published)) {
      return(NULL)
    }
    estimated_months <- .nowcast_accuracy_identify_estimated_months(
      vintage_unprojected = unprojected,
      vintage_published = published,
      vintage_date = vintage_date
    )
    periods <- .nowcast_accuracy_scored_periods(vintage_date, estimated_months)
    bind_rows(lapply(catalog$layer_id, function(layer_id) {
      estimated <- read_layer(vintage_dir, layer_id)
      final_for_layer <- if (layer_id == "final") {
        reference_final
      } else if (!is.null(reference_layers[[layer_id]])) {
        .nowcast_accuracy_identify_final_months(
          reference_layers$unprojected,
          reference_layers[[layer_id]]
        )
      } else {
        reference_final
      }
      if (is.null(estimated) || is.null(final_for_layer)) {
        return(NULL)
      }
      .nowcast_accuracy_score_vintage_layer(
        estimated_monthly = estimated,
        final_monthly = final_for_layer,
        periods = periods,
        version = version,
        layer_id = layer_id,
        source_id = NOWCAST_ACCURACY_PRIMARY_SOURCE,
        vintage_date = vintage_date
      )
    }))
  })
  scores <- bind_rows(score_rows)
  if (is.null(scores) || nrow(scores) == 0) {
    scores <- tibble(
      version = character(), layer_id = character(), source_id = character(),
      vintage_date = as.Date(character()), period_id = character(),
      period_kind = character(), period_label = character(),
      iso2 = character(), fuel = character(), sector = character(),
      estimated_mt = numeric(), final_mt = numeric(),
      signed_error_mt = numeric(), absolute_error_mt = numeric(),
      relative_absolute_error_pct = numeric(), coverage_frac = numeric(),
      missing_final = logical(), yoy_trend_error_pp = numeric(),
      trend_direction_agree = logical()
    )
  }

  if (!is.null(external_dir) && nzchar(external_dir)) {
    external_path <- file.path(external_dir, "external_sources.csv")
    if (file.exists(external_path)) {
      external <- readr::read_csv(external_path, show_col_types = FALSE)
      external_monthly <- external %>%
        filter(period == "monthly") %>%
        mutate(
          iso2 = as.character(iso2),
          date = lubridate::floor_date(as.Date(date), "month"),
          fuel = FUEL_TOTAL,
          sector = SECTOR_ALL,
          value = value_mt * NOWCAST_ACCURACY_TONNES_PER_MT,
          unit = "t"
        )
      supporting <- bind_rows(lapply(vintage_dirs, function(vintage_dir) {
        meta_path <- file.path(vintage_dir, "metadata.json")
        if (!file.exists(meta_path)) {
          return(NULL)
        }
        meta <- jsonlite::read_json(meta_path)
        published <- read_layer(vintage_dir, "final")
        if (is.null(published)) {
          return(NULL)
        }
        estimated_months <- .nowcast_accuracy_identify_estimated_months(
          read_layer(vintage_dir, "unprojected"),
          published,
          as.Date(meta$vintage_date)
        )
        periods <- .nowcast_accuracy_scored_periods(
          as.Date(meta$vintage_date),
          estimated_months
        )
        bind_rows(lapply(split(external_monthly, external_monthly$source_id), function(src) {
          .nowcast_accuracy_score_vintage_layer(
            estimated_monthly = published,
            final_monthly = src,
            periods = periods,
            version = meta$version,
            layer_id = "final",
            source_id = unique(src$source_id)[[1]],
            vintage_date = as.Date(meta$vintage_date)
          )
        }))
      }))
      scores <- bind_rows(scores, supporting)
    }
  }

  selected_vintages <- sort(unique(as.Date(scores$vintage_date)))
  reference <- list(
    as_of = reference_meta$as_of,
    identity = reference_meta$identity,
    sources = unlist(reference_meta$sources),
    coverage = reference_meta$coverage,
    scored_months_are_final = isTRUE(reference_meta$scored_months_are_final)
  )

  result <- build_nowcast_accuracy_report(
    output_dir = output_dir,
    vintage_scores = scores,
    reference = reference,
    selected_vintages = selected_vintages
  )
  if (!file.exists(result$summary_md)) {
    stop("Nowcast accuracy summary is missing: ", result$summary_md)
  }
  message("[score_nowcast_accuracy.R] Wrote ", result$summary_md)
}

args <- commandArgs(trailingOnly = TRUE)
if (length(args) < 1) {
  usage()
  quit(status = 1)
}
run_score(parse_options(args))
