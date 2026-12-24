.nowcast_accuracy_theme <- function() {
  ggplot2::theme_minimal(base_size = 11) +
    ggplot2::theme(
      plot.title.position = "plot",
      panel.grid.minor = ggplot2::element_blank(),
      legend.position = "bottom",
      strip.text = ggplot2::element_text(face = "bold", size = 8)
    )
}


.nowcast_accuracy_save_plot <- function(plot, filepath, width = 10, height = 6) {
  ggplot2::ggsave(filepath, plot = plot, width = width, height = height, dpi = 120)
  filepath
}


.nowcast_accuracy_empty_plot <- function(filepath, title, subtitle) {
  plot <- ggplot2::ggplot() +
    ggplot2::labs(title = title, subtitle = subtitle) +
    .nowcast_accuracy_theme()
  .nowcast_accuracy_save_plot(plot, filepath, width = 8, height = 3)
}


.plot_nowcast_accuracy_eu_error_by_layer <- function(summaries, filepath) {
  plot_data <- summaries %>%
    dplyr::filter(
      .data$iso2 == "EU",
      .data$fuel == FUEL_TOTAL,
      .data$sector == SECTOR_ALL,
      .data$source_id == NOWCAST_ACCURACY_PRIMARY_SOURCE
    )
  if (nrow(plot_data) == 0) {
    return(.nowcast_accuracy_empty_plot(
      filepath,
      "EU nowcast error by layer",
      "Median absolute error | EU total | Mt CO2 | no scored rows"
    ))
  }
  plot <- ggplot2::ggplot(plot_data, ggplot2::aes(
    x = .data$period_id,
    y = .data$median_ae_mt,
    fill = .data$version
  )) +
    ggplot2::geom_col(position = "dodge") +
    ggplot2::facet_wrap(~layer_id, ncol = 1, scales = "free_y") +
    ggplot2::labs(
      title = "EU nowcast error by layer",
      subtitle = "Median absolute error | EU total | Mt CO2 | equal vintage weight",
      x = NULL,
      y = NULL,
      fill = NULL
    ) +
    .nowcast_accuracy_theme()
  .nowcast_accuracy_save_plot(plot, filepath)
}


.plot_nowcast_accuracy_country_ranking <- function(compared, filepath) {
  plot_data <- compared %>%
    dplyr::filter(
      .data$layer_id == "final",
      .data$source_id == NOWCAST_ACCURACY_PRIMARY_SOURCE,
      .data$period_id %in% c("recent_1", "ytd"),
      .data$fuel == FUEL_TOTAL,
      .data$sector == SECTOR_ALL,
      .data$iso2 != "EU"
    ) %>%
    dplyr::mutate(
      ae_for_rank = dplyr::coalesce(.data$median_ae_mt_target, .data$median_ae_mt_base)
    ) %>%
    dplyr::group_by(.data$iso2) %>%
    dplyr::summarise(ae_for_rank = mean(.data$ae_for_rank, na.rm = TRUE), .groups = "drop") %>%
    dplyr::arrange(dplyr::desc(.data$ae_for_rank)) %>%
    dplyr::slice_head(n = 15)
  if (nrow(plot_data) == 0) {
    return(.nowcast_accuracy_empty_plot(
      filepath,
      "Country ranking of published nowcast error",
      "Median absolute error | country totals | Mt CO2 | no scored rows"
    ))
  }
  detail <- compared %>%
    dplyr::filter(
      .data$layer_id == "final",
      .data$source_id == NOWCAST_ACCURACY_PRIMARY_SOURCE,
      .data$period_id %in% c("recent_1", "ytd"),
      .data$fuel == FUEL_TOTAL,
      .data$sector == SECTOR_ALL,
      .data$iso2 %in% plot_data$iso2
    ) %>%
    tidyr::pivot_longer(
      c("median_ae_mt_base", "median_ae_mt_target"),
      names_to = "version_col",
      values_to = "median_ae_mt"
    ) %>%
    dplyr::mutate(
      version = dplyr::if_else(
        grepl("target", .data$version_col),
        "pr",
        "master"
      )
    )
  plot <- ggplot2::ggplot(detail, ggplot2::aes(
    x = stats::reorder(.data$iso2, .data$median_ae_mt, FUN = function(x) mean(x, na.rm = TRUE)),
    y = .data$median_ae_mt,
    fill = .data$version
  )) +
    ggplot2::geom_col(position = "dodge") +
    ggplot2::coord_flip() +
    ggplot2::facet_wrap(~period_id, scales = "free_x") +
    ggplot2::labs(
      title = "Country ranking of published nowcast error",
      subtitle = "Median absolute error | country totals | Mt CO2 | recent month and YTD",
      x = NULL,
      y = NULL,
      fill = NULL
    ) +
    .nowcast_accuracy_theme()
  .nowcast_accuracy_save_plot(plot, filepath)
}


.plot_nowcast_accuracy_fuel_sector_ranking <- function(compared, filepath) {
  plot_data <- compared %>%
    dplyr::filter(
      .data$layer_id == "final",
      .data$source_id == NOWCAST_ACCURACY_PRIMARY_SOURCE,
      .data$period_id == "recent_1",
      .data$iso2 == "EU",
      .data$fuel != FUEL_TOTAL
    ) %>%
    dplyr::mutate(
      fuel_sector = paste(.data$fuel, .data$sector, sep = " / ")
    )
  if (nrow(plot_data) == 0) {
    return(.nowcast_accuracy_empty_plot(
      filepath,
      "EU fuel-sector nowcast error",
      "PR median absolute error | EU | recent month | Mt CO2 | no scored rows"
    ))
  }
  plot <- ggplot2::ggplot(plot_data, ggplot2::aes(
    x = stats::reorder(.data$fuel_sector, .data$median_ae_mt_target),
    y = .data$median_ae_mt_target,
    fill = .data$ae_outcome
  )) +
    ggplot2::geom_col() +
    ggplot2::coord_flip() +
    ggplot2::labs(
      title = "EU fuel-sector nowcast error",
      subtitle = "PR median absolute error | EU | recent month | Mt CO2 | fill is change vs master",
      x = NULL,
      y = NULL,
      fill = NULL
    ) +
    .nowcast_accuracy_theme()
  .nowcast_accuracy_save_plot(plot, filepath)
}


.nowcast_accuracy_fmt_mt <- function(value, digits = 2) {
  number <- suppressWarnings(as.numeric(value))
  ifelse(
    is.na(number),
    "NA",
    formatC(number, format = "f", digits = digits, big.mark = ",")
  )
}


.nowcast_accuracy_fmt_delta <- function(value, digits = 2) {
  number <- suppressWarnings(as.numeric(value))
  ifelse(
    is.na(number),
    "NA",
    paste0(
      ifelse(number > 0, "+", ""),
      formatC(number, format = "f", digits = digits)
    )
  )
}


.nowcast_accuracy_md_table <- function(headers, rows) {
  if (is.null(rows) || nrow(rows) == 0) {
    return("_No rows available._")
  }
  rows <- as.data.frame(rows, stringsAsFactors = FALSE)
  body <- apply(rows, 1, function(row) paste0("| ", paste(row, collapse = " | "), " |"))
  c(
    paste0("| ", paste(headers, collapse = " | "), " |"),
    paste0("| ", paste(rep("---", length(headers)), collapse = " | "), " |"),
    body
  )
}


.nowcast_accuracy_pick_eu <- function(compared, wanted_period_id, layer_id = "final") {
  compared %>%
    dplyr::filter(
      .data$layer_id == layer_id,
      .data$source_id == NOWCAST_ACCURACY_PRIMARY_SOURCE,
      .data$period_id == wanted_period_id,
      .data$iso2 == "EU",
      .data$fuel == FUEL_TOTAL,
      .data$sector == SECTOR_ALL
    )
}


.write_nowcast_accuracy_summary_md <- function(
  path,
  compared,
  coverage,
  reference,
  selected_vintages,
  outcome_counts,
  layer_catalog = nowcast_accuracy_layer_catalog()
) {
  recent <- .nowcast_accuracy_pick_eu(compared, "recent_1")
  ytd <- .nowcast_accuracy_pick_eu(compared, "ytd")
  year <- .nowcast_accuracy_pick_eu(compared, "last_full_year")
  h1 <- .nowcast_accuracy_pick_eu(compared, "last_full_h1")
  first_or <- function(df, col) {
    if (nrow(df) == 0 || !col %in% names(df)) {
      NA_real_
    } else {
      df[[col]][[1]]
    }
  }

  headline <- paste0(
    "**Published final-layer EU median AE:** recent month **",
    .nowcast_accuracy_fmt_mt(first_or(recent, "median_ae_mt_target")),
    " Mt** (PR) vs **",
    .nowcast_accuracy_fmt_mt(first_or(recent, "median_ae_mt_base")),
    " Mt** (master), change **",
    .nowcast_accuracy_fmt_delta(first_or(recent, "delta_ae_mt")),
    " Mt**; YTD **",
    .nowcast_accuracy_fmt_mt(first_or(ytd, "median_ae_mt_target")),
    " Mt** vs **",
    .nowcast_accuracy_fmt_mt(first_or(ytd, "median_ae_mt_base")),
    " Mt**, change **",
    .nowcast_accuracy_fmt_delta(first_or(ytd, "delta_ae_mt")),
    " Mt**."
  )

  coverage_matched <- isTRUE(coverage$same_vintages) && isTRUE(coverage$same_series)
  answers <- c(
    paste0(
      "1. Did published final series get closer to later final data? **",
      dplyr::case_when(
        first_or(recent, "ae_outcome") == "improved" &&
          first_or(ytd, "ae_outcome") == "improved" ~ "Yes (recent month and YTD)",
        first_or(recent, "ae_outcome") == "worsened" &&
          first_or(ytd, "ae_outcome") == "worsened" ~ "No (recent month and YTD worsened)",
        TRUE ~ "Mixed"
      ),
      "**"
    ),
    paste0(
      "2. Recent-month and YTD error vs master: recent **",
      first_or(recent, "ae_outcome"),
      "**, YTD **",
      first_or(ytd, "ae_outcome"),
      "**."
    ),
    paste0(
      "3. Last full year **",
      first_or(year, "ae_outcome"),
      "** (trend direction agreement PR ",
      .nowcast_accuracy_fmt_mt(first_or(year, "trend_direction_agree_frac_target"), 2),
      "); last full H1 **",
      first_or(h1, "ae_outcome"),
      "**."
    ),
    "4. Worst country-sector-fuel regressions are in the collapsed tables below.",
    paste0(
      "5. Coverage matched: **",
      ifelse(coverage_matched, "yes", "no"),
      "** (shared series ",
      coverage$n_shared,
      "; base-only ",
      coverage$n_base_only,
      "; target-only ",
      coverage$n_target_only,
      ")."
    )
  )

  layer_rows <- compared %>%
    dplyr::filter(
      .data$source_id == NOWCAST_ACCURACY_PRIMARY_SOURCE,
      .data$iso2 == "EU",
      .data$fuel == FUEL_TOTAL,
      .data$sector == SECTOR_ALL,
      .data$period_id %in% c("recent_1", "ytd", "last_full_year", "last_full_h1")
    ) %>%
    dplyr::left_join(layer_catalog, by = "layer_id") %>%
    dplyr::arrange(.data$layer_order, .data$period_id) %>%
    dplyr::transmute(
      layer = .data$layer_label,
      period = .data$period_id,
      pr_ae_mt = .nowcast_accuracy_fmt_mt(.data$median_ae_mt_target),
      master_ae_mt = .nowcast_accuracy_fmt_mt(.data$median_ae_mt_base),
      change_mt = .nowcast_accuracy_fmt_delta(.data$delta_ae_mt)
    )

  worst <- compared %>%
    dplyr::filter(
      .data$layer_id == "final",
      .data$source_id == NOWCAST_ACCURACY_PRIMARY_SOURCE,
      .data$ae_outcome == "worsened"
    ) %>%
    dplyr::arrange(dplyr::desc(.data$delta_ae_mt)) %>%
    dplyr::slice_head(n = 10) %>%
    dplyr::transmute(
      series = paste(.data$iso2, .data$fuel, .data$sector, .data$period_id, sep = " / "),
      delta_ae_mt = .nowcast_accuracy_fmt_delta(.data$delta_ae_mt)
    )

  lines <- c(
    "# Nowcast accuracy report",
    "",
    headline,
    "",
    paste0(
      "Last full year AE change ",
      .nowcast_accuracy_fmt_delta(first_or(year, "delta_ae_mt")),
      " Mt; last full H1 ",
      .nowcast_accuracy_fmt_delta(first_or(h1, "delta_ae_mt")),
      " Mt; vintage AE spread (PR recent) ",
      .nowcast_accuracy_fmt_mt(first_or(recent, "vintage_spread_ae_mt_target")),
      " Mt; coverage matched: ",
      ifelse(coverage_matched, "yes", "no"),
      "."
    ),
    "",
    "## Merge summary",
    answers,
    "",
    "## EU error by layer",
    .nowcast_accuracy_md_table(
      c("Layer", "Period", "PR AE (Mt)", "Master AE (Mt)", "Change (Mt)"),
      layer_rows
    ),
    "",
    "## Key plots",
    "![EU error by layer](plots/eu_error_by_layer.png)",
    "",
    "![Country ranking](plots/country_ranking.png)",
    "",
    "![Fuel-sector ranking](plots/fuel_sector_ranking.png)",
    "",
    "<details>",
    "<summary>Worst published-layer regressions and improved/worsened counts</summary>",
    "",
    paste0(
      "Improved series: **",
      outcome_counts$series_improved,
      "**; worsened: **",
      outcome_counts$series_worsened,
      "**; same: **",
      outcome_counts$series_same,
      "**."
    ),
    "",
    .nowcast_accuracy_md_table(c("Series", "Delta AE (Mt)"), worst),
    "",
    "</details>",
    "",
    "<details>",
    "<summary>Coverage and fully informed reference</summary>",
    "",
    paste0("- Selected vintages: `", paste(as.character(selected_vintages), collapse = ", "), "`"),
    paste0("- Reference as-of: `", reference$as_of, "`"),
    paste0("- Reference identity: `", reference$identity, "`"),
    paste0("- Sources included: ", paste(reference$sources, collapse = ", ")),
    paste0(
      "- Country-sector-fuel coverage: ",
      reference$coverage$n_series,
      " series; ",
      reference$coverage$n_iso2,
      " regions; ",
      reference$coverage$n_months,
      " final months"
    ),
    paste0(
      "- Scored months are final (present in unprojected Eurostat CO2): **",
      ifelse(isTRUE(reference$scored_months_are_final), "yes", "no"),
      "**"
    ),
    paste0("- Shared scored series: ", coverage$n_shared),
    "",
    "</details>",
    "",
    "<details>",
    "<summary>Supporting source checks</summary>",
    "",
    "Supporting overlapping sources are scored after the primary tracker reference.",
    "They do not replace the fully informed tracker reference as the merge score.",
    "",
    "</details>",
    ""
  )
  writeLines(lines, path)
  path
}


plot_nowcast_accuracy_report <- function(
  output_dir,
  compared,
  summaries,
  coverage,
  reference,
  selected_vintages,
  outcome_counts
) {
  plots_dir <- file.path(output_dir, "plots")
  create_dir(plots_dir)
  .plot_nowcast_accuracy_eu_error_by_layer(
    summaries,
    file.path(plots_dir, "eu_error_by_layer.png")
  )
  .plot_nowcast_accuracy_country_ranking(
    compared,
    file.path(plots_dir, "country_ranking.png")
  )
  .plot_nowcast_accuracy_fuel_sector_ranking(
    compared,
    file.path(plots_dir, "fuel_sector_ranking.png")
  )
  .write_nowcast_accuracy_summary_md(
    file.path(output_dir, "summary.md"),
    compared = compared,
    coverage = coverage,
    reference = reference,
    selected_vintages = selected_vintages,
    outcome_counts = outcome_counts
  )
}
