#' Build nowcast-accuracy scores and the CI report from collected vintage tables.
#'
#' Reads monthly CO2 layer tables already produced by vintage and reference
#' collection. It does not call `get_co2()` or forecast internals.
#'
#' @param output_dir Directory for score tables, plots, and `summary.md`.
#' @param scores Optional pre-built series-level score table.
#' @param vintage_scores Series-level scores for every version, layer, source,
#'   vintage, period, and country-sector-fuel series.
#' @param reference Fully informed reference metadata list.
#' @param selected_vintages Vintage month-end dates scored in this run.
#' @param base_version Label of the reference package version, usually `master`.
#' @param target_version Label of the PR package version.
#'
#' @return A list with scores, summaries, version comparison, coverage, and
#'   the summary path.
#' @export
build_nowcast_accuracy_report <- function(
  output_dir,
  vintage_scores,
  reference,
  selected_vintages,
  base_version = "master",
  target_version = "pr"
) {
  create_dir(output_dir)
  summaries <- .nowcast_accuracy_equal_vintage_summary(vintage_scores)
  compared <- .nowcast_accuracy_compare_versions(
    summaries,
    base_version = base_version,
    target_version = target_version
  )
  coverage <- .nowcast_accuracy_coverage_match(
    vintage_scores,
    base_version = base_version,
    target_version = target_version
  )
  outcome_counts <- .nowcast_accuracy_outcome_counts(compared, layer_id = "final")

  readr::write_csv(vintage_scores, file.path(output_dir, "series_scores.csv"))
  readr::write_csv(summaries, file.path(output_dir, "vintage_layer_summaries.csv"))
  readr::write_csv(compared, file.path(output_dir, "version_comparison.csv"))
  jsonlite::write_json(
    list(coverage = coverage, reference = reference, outcomes = outcome_counts),
    file.path(output_dir, "coverage.json"),
    auto_unbox = TRUE,
    pretty = TRUE
  )

  plot_nowcast_accuracy_report(
    output_dir = output_dir,
    compared = compared,
    summaries = summaries,
    coverage = coverage,
    reference = reference,
    selected_vintages = selected_vintages,
    outcome_counts = outcome_counts
  )

  list(
    scores = vintage_scores,
    summaries = summaries,
    compared = compared,
    coverage = coverage,
    outcome_counts = outcome_counts,
    summary_md = file.path(output_dir, "summary.md")
  )
}


.nowcast_accuracy_read_layer_table <- function(path) {
  if (!file.exists(path)) {
    return(NULL)
  }
  if (grepl("\\.parquet$", path)) {
    arrow::read_parquet(path)
  } else {
    readr::read_csv(path, show_col_types = FALSE)
  }
}


.nowcast_accuracy_find_artifact <- function(artifacts_dir, stage) {
  prefix <- unname(PIPELINE_ARTIFACT_STAGES[[stage]])
  if (is.null(prefix) || !dir.exists(artifacts_dir)) {
    return(NA_character_)
  }
  matches <- list.files(
    artifacts_dir,
    pattern = paste0("^", prefix, ".*\\.parquet$"),
    full.names = TRUE
  )
  matches <- matches[!grepl("_provenance\\.parquet$", matches)]
  if (length(matches) == 0) {
    return(NA_character_)
  }
  matches[[1]]
}


.nowcast_accuracy_collect_layers_from_artifacts <- function(artifacts_dir, published) {
  catalog <- nowcast_accuracy_layer_catalog()
  layers <- lapply(seq_len(nrow(catalog)), function(i) {
    row <- catalog[i, ]
    path <- .nowcast_accuracy_find_artifact(artifacts_dir, row$artifact_stage)
    table <- if (is.na(path)) {
      if (isTRUE(row$is_published_final)) published else NULL
    } else {
      .nowcast_accuracy_read_layer_table(path)
    }
    if (is.null(table)) {
      return(NULL)
    }
    normalised <- tryCatch(
      .nowcast_accuracy_normalise_monthly_co2(table, layer_id = row$layer_id),
      error = function(e) NULL
    )
    normalised
  })
  names(layers) <- catalog$layer_id
  layers
}
