NOWCAST_ACCURACY_HOLDOUT_RULE_VERSION <- 1L
NOWCAST_ACCURACY_HOLDOUT_FRACTION <- 0.1
NOWCAST_ACCURACY_CI_FRACTION <- 0.1
NOWCAST_ACCURACY_N_RECENT_MONTHS <- 3L
NOWCAST_ACCURACY_PRIMARY_SOURCE <- "tracker_reference"
NOWCAST_ACCURACY_AE_TIE_TOLERANCE <- 1e-9
NOWCAST_ACCURACY_TONNES_PER_MT <- 1e6


nowcast_accuracy_layer_catalog <- function() {
  tibble::tibble(
    layer_id = c("unprojected", "projected", "final"),
    layer_label = c(
      "Unprojected Eurostat CO2",
      "Projected through latest month",
      "Published final series"
    ),
    artifact_stage = c(
      "get_co2_from_eurostat_cons",
      "project_until_now",
      "final"
    ),
    is_published_final = c(FALSE, FALSE, TRUE),
    layer_order = c(1L, 2L, 3L)
  )
}


nowcast_accuracy_holdout_rule <- function() {
  list(
    version = NOWCAST_ACCURACY_HOLDOUT_RULE_VERSION,
    fraction = NOWCAST_ACCURACY_HOLDOUT_FRACTION,
    description = paste(
      "A scoreable month-end date d is in the locked verification set when",
      "(year(d) * 12 + month(d)) %% 10 == 0.",
      "The rule is applied independently to each month-end, is stratified across",
      "years and calendar months (and therefore quarters), and never reassigns a",
      "date once it is scoreable. New months use the same formula."
    )
  )
}


.nowcast_accuracy_month_ends <- function(dates) {
  lubridate::ceiling_date(as.Date(dates), "month") - 1
}


.nowcast_accuracy_month_starts <- function(dates) {
  lubridate::floor_date(as.Date(dates), "month")
}


.nowcast_accuracy_month_index <- function(dates) {
  dates <- as.Date(dates)
  as.integer(lubridate::year(dates) * 12L + lubridate::month(dates))
}


.nowcast_accuracy_is_locked_vintage <- function(dates) {
  .nowcast_accuracy_month_index(dates) %% 10L == 0L
}


.nowcast_accuracy_assign_holdout <- function(scoreable_dates) {
  dates <- sort(unique(as.Date(scoreable_dates)))
  tibble::tibble(
    vintage_date = dates,
    year = as.integer(lubridate::year(dates)),
    quarter = as.integer(lubridate::quarter(dates)),
    month_index = .nowcast_accuracy_month_index(dates),
    set = dplyr::if_else(
      .nowcast_accuracy_is_locked_vintage(dates),
      "locked",
      "ci_pool"
    )
  )
}


.nowcast_accuracy_select_ci_vintages <- function(
  ci_pool_dates,
  fraction = NOWCAST_ACCURACY_CI_FRACTION
) {
  dates <- sort(unique(as.Date(ci_pool_dates)))
  if (length(dates) == 0) {
    return(as.Date(character()))
  }

  pool <- tibble::tibble(
    vintage_date = dates,
    quarter = as.integer(lubridate::quarter(dates))
  )
  selected <- pool %>%
    dplyr::group_by(.data$quarter) %>%
    dplyr::arrange(.data$vintage_date, .by_group = TRUE) %>%
    dplyr::group_modify(function(group, keys) {
      n <- nrow(group)
      n_select <- as.integer(round(n * fraction))
      if (n_select < 1L && n >= 1L) {
        n_select <- 1L
      }
      n_select <- min(n_select, n)
      if (n_select < 1L) {
        return(group[0, , drop = FALSE])
      }
      idx <- unique(as.integer(round((seq_len(n_select) - 0.5) * n / n_select)))
      idx <- pmax(1L, pmin(n, idx))
      group[idx, , drop = FALSE]
    }) %>%
    dplyr::ungroup() %>%
    dplyr::arrange(.data$vintage_date)

  selected$vintage_date
}


.nowcast_accuracy_value_mt <- function(value, unit = "t") {
  unit <- tolower(as.character(unit))
  unit <- dplyr::if_else(is.na(unit) | !nzchar(unit), "t", unit)
  dplyr::case_when(
    unit %in% c("mt", "m t", "mt co2", "mtco2") ~ as.numeric(value),
    unit %in% c("kt", "kt co2") ~ as.numeric(value) / 1e3,
    TRUE ~ as.numeric(value) / NOWCAST_ACCURACY_TONNES_PER_MT
  )
}


.nowcast_accuracy_normalise_monthly_co2 <- function(data, layer_id = NA_character_) {
  keys <- c("iso2", "date", "fuel", "sector")
  missing_keys <- setdiff(keys, names(data))
  has_value <- "value" %in% names(data)
  has_value_mt <- "value_mt" %in% names(data)
  if (length(missing_keys) > 0 || (!has_value && !has_value_mt)) {
    stop(
      paste0(
        "CO2 table is missing required columns: ",
        paste(c(missing_keys, if (!has_value && !has_value_mt) "value or value_mt"), collapse = ", ")
      ),
      call. = FALSE
    )
  }

  has_estimate <- "estimate" %in% names(data)
  has_unit <- "unit" %in% names(data)
  out <- data %>%
    dplyr::mutate(
      date = .nowcast_accuracy_month_starts(.data$date),
      iso2 = as.character(.data$iso2),
      fuel = as.character(.data$fuel),
      sector = as.character(.data$sector),
      estimate = if (has_estimate) as.character(.data$estimate) else "central",
      unit = if (has_unit) as.character(.data$unit) else "t",
      value_mt = if (has_value_mt) {
        as.numeric(.data$value_mt)
      } else {
        .nowcast_accuracy_value_mt(.data$value, .data$unit)
      }
    )
  if (has_estimate) {
    out <- dplyr::filter(out, .data$estimate == "central")
  }
  out <- out %>%
    dplyr::group_by(.data$iso2, .data$date, .data$fuel, .data$sector) %>%
    dplyr::summarise(
      value_mt = if (all(is.na(.data$value_mt))) {
        NA_real_
      } else {
        sum(.data$value_mt, na.rm = TRUE)
      },
      .groups = "drop"
    )

  if (!is.na(layer_id)) {
    out$layer_id <- layer_id
  }
  out
}


.nowcast_accuracy_identify_final_months <- function(reference_unprojected, reference_final) {
  unprojected <- .nowcast_accuracy_normalise_monthly_co2(reference_unprojected)
  published <- .nowcast_accuracy_normalise_monthly_co2(reference_final)
  # Eurostat unprojected rows have no derived `total` fuel. A country-month is
  # final when any unprojected fuel exists; keep published totals on those months.
  known_months <- unprojected %>%
    dplyr::filter(is.finite(.data$value_mt)) %>%
    dplyr::distinct(.data$iso2, .data$date)

  published %>%
    dplyr::inner_join(known_months, by = c("iso2", "date")) %>%
    dplyr::filter(is.finite(.data$value_mt)) %>%
    dplyr::mutate(is_final = TRUE)
}


.nowcast_accuracy_identify_estimated_months <- function(
  vintage_unprojected,
  vintage_published,
  vintage_date
) {
  vintage_date <- as.Date(vintage_date)
  published <- .nowcast_accuracy_normalise_monthly_co2(vintage_published)
  keys <- c("iso2", "date", "fuel", "sector")

  if (is.null(vintage_unprojected) || nrow(vintage_unprojected) == 0) {
    estimated <- published %>%
      dplyr::filter(.data$date <= .nowcast_accuracy_month_starts(vintage_date))
  } else {
    known <- .nowcast_accuracy_normalise_monthly_co2(vintage_unprojected) %>%
      dplyr::filter(is.finite(.data$value_mt)) %>%
      dplyr::select(dplyr::all_of(keys))
    estimated <- published %>%
      dplyr::anti_join(known, by = keys) %>%
      dplyr::filter(.data$date <= .nowcast_accuracy_month_starts(vintage_date))
  }

  estimated %>%
    dplyr::distinct(.data$date) %>%
    dplyr::arrange(.data$date) %>%
    dplyr::pull(.data$date)
}


.nowcast_accuracy_scored_periods <- function(
  vintage_date,
  estimated_months,
  n_recent = NOWCAST_ACCURACY_N_RECENT_MONTHS
) {
  vintage_date <- as.Date(vintage_date)
  estimated_months <- sort(unique(as.Date(estimated_months)))
  estimated_months <- estimated_months[
    estimated_months <= .nowcast_accuracy_month_starts(vintage_date)
  ]
  n_recent <- as.integer(n_recent)
  recent <- utils::tail(estimated_months, n_recent)
  latest_scored <- if (length(recent) == 0) {
    as.Date(NA)
  } else {
    max(recent)
  }

  last_full_year <- as.integer(lubridate::year(vintage_date))
  if (lubridate::month(vintage_date) < 12L) {
    last_full_year <- last_full_year - 1L
  }
  last_full_h1_year <- as.integer(lubridate::year(vintage_date))
  if (vintage_date < as.Date(sprintf("%d-06-30", last_full_h1_year))) {
    last_full_h1_year <- last_full_h1_year - 1L
  }

  periods <- list()
  if (length(recent) > 0) {
    for (i in seq_along(recent)) {
      lag <- length(recent) - i + 1L
      periods[[length(periods) + 1L]] <- tibble::tibble(
        period_id = paste0("recent_", lag),
        period_label = paste0("Recent month T-", lag - 1L),
        period_kind = "recent_month",
        start_month = recent[[i]],
        end_month = recent[[i]],
        months = list(recent[[i]])
      )
    }
  }
  if (!is.na(latest_scored)) {
    ytd_start <- as.Date(sprintf("%d-01-01", lubridate::year(latest_scored)))
    ytd_months <- seq.Date(ytd_start, latest_scored, by = "month")
    periods[[length(periods) + 1L]] <- tibble::tibble(
      period_id = "ytd",
      period_label = "Year to date",
      period_kind = "ytd",
      start_month = ytd_start,
      end_month = latest_scored,
      months = list(ytd_months)
    )
  }
  year_months <- seq.Date(
    as.Date(sprintf("%d-01-01", last_full_year)),
    as.Date(sprintf("%d-12-01", last_full_year)),
    by = "month"
  )
  periods[[length(periods) + 1L]] <- tibble::tibble(
    period_id = "last_full_year",
    period_label = paste0("Last full year ", last_full_year),
    period_kind = "last_full_year",
    start_month = min(year_months),
    end_month = max(year_months),
    months = list(year_months)
  )
  h1_months <- seq.Date(
    as.Date(sprintf("%d-01-01", last_full_h1_year)),
    as.Date(sprintf("%d-06-01", last_full_h1_year)),
    by = "month"
  )
  periods[[length(periods) + 1L]] <- tibble::tibble(
    period_id = "last_full_h1",
    period_label = paste0("Last full H1 ", last_full_h1_year),
    period_kind = "last_full_h1",
    start_month = min(h1_months),
    end_month = max(h1_months),
    months = list(h1_months)
  )

  dplyr::bind_rows(periods) %>%
    dplyr::mutate(vintage_date = vintage_date)
}


.nowcast_accuracy_period_total <- function(monthly, months) {
  months <- as.Date(months)
  monthly %>%
    dplyr::filter(.data$date %in% months) %>%
    dplyr::group_by(.data$iso2, .data$fuel, .data$sector) %>%
    dplyr::summarise(
      n_months_present = sum(is.finite(.data$value_mt)),
      n_months_expected = length(months),
      value_mt = if (all(is.na(.data$value_mt))) {
        NA_real_
      } else {
        sum(.data$value_mt, na.rm = TRUE)
      },
      .groups = "drop"
    ) %>%
    dplyr::mutate(
      coverage_frac = .data$n_months_present / .data$n_months_expected
    )
}


.nowcast_accuracy_yoy_pct <- function(current, previous) {
  dplyr::if_else(
    is.finite(previous) & previous != 0,
    100 * (current - previous) / previous,
    NA_real_
  )
}


.nowcast_accuracy_previous_months <- function(months) {
  months <- as.Date(months)
  .nowcast_accuracy_month_starts(months - lubridate::years(1))
}


.nowcast_accuracy_score_period <- function(
  estimated_monthly,
  final_monthly,
  period,
  version,
  layer_id,
  source_id,
  vintage_date
) {
  months <- period$months[[1]]
  estimated <- .nowcast_accuracy_period_total(estimated_monthly, months) %>%
    dplyr::rename(
      estimated_mt = "value_mt",
      estimated_coverage = "coverage_frac",
      estimated_n_months = "n_months_present"
    )
  final <- .nowcast_accuracy_period_total(final_monthly, months) %>%
    dplyr::rename(
      final_mt = "value_mt",
      final_coverage = "coverage_frac",
      final_n_months = "n_months_present"
    )

  scores <- estimated %>%
    dplyr::full_join(final, by = c("iso2", "fuel", "sector")) %>%
    dplyr::mutate(
      version = version,
      layer_id = layer_id,
      source_id = source_id,
      vintage_date = as.Date(vintage_date),
      period_id = period$period_id[[1]],
      period_kind = period$period_kind[[1]],
      period_label = period$period_label[[1]],
      start_month = period$start_month[[1]],
      end_month = period$end_month[[1]],
      n_months_expected = dplyr::coalesce(
        .data$n_months_expected.x,
        .data$n_months_expected.y
      ),
      signed_error_mt = .data$estimated_mt - .data$final_mt,
      absolute_error_mt = abs(.data$signed_error_mt),
      relative_absolute_error_pct = dplyr::if_else(
        is.finite(.data$final_mt) & .data$final_mt != 0,
        100 * .data$absolute_error_mt / abs(.data$final_mt),
        NA_real_
      ),
      coverage_frac = dplyr::if_else(
        is.finite(.data$estimated_coverage) & is.finite(.data$final_coverage),
        pmin(.data$estimated_coverage, .data$final_coverage),
        NA_real_
      ),
      missing_final = is.na(.data$final_mt),
      yoy_trend_error_pp = NA_real_,
      trend_direction_agree = NA
    ) %>%
    dplyr::select(-dplyr::any_of(c("n_months_expected.x", "n_months_expected.y")))

  if (period$period_kind[[1]] %in% c("last_full_year", "last_full_h1")) {
    prev_months <- .nowcast_accuracy_previous_months(months)
    estimated_prev <- .nowcast_accuracy_period_total(estimated_monthly, prev_months)
    final_prev <- .nowcast_accuracy_period_total(final_monthly, prev_months)
    yoy <- estimated %>%
      dplyr::select("iso2", "fuel", "sector", "estimated_mt") %>%
      dplyr::left_join(
        estimated_prev %>%
          dplyr::select("iso2", "fuel", "sector", prev_est = "value_mt"),
        by = c("iso2", "fuel", "sector")
      ) %>%
      dplyr::left_join(
        final %>% dplyr::select("iso2", "fuel", "sector", "final_mt"),
        by = c("iso2", "fuel", "sector")
      ) %>%
      dplyr::left_join(
        final_prev %>%
          dplyr::select("iso2", "fuel", "sector", prev_final = "value_mt"),
        by = c("iso2", "fuel", "sector")
      ) %>%
      dplyr::mutate(
        estimated_yoy_pct = .nowcast_accuracy_yoy_pct(
          .data$estimated_mt,
          .data$prev_est
        ),
        final_yoy_pct = .nowcast_accuracy_yoy_pct(.data$final_mt, .data$prev_final),
        yoy_trend_error_pp = .data$estimated_yoy_pct - .data$final_yoy_pct,
        trend_direction_agree = dplyr::if_else(
          is.finite(.data$estimated_yoy_pct) & is.finite(.data$final_yoy_pct),
          sign(.data$estimated_yoy_pct) == sign(.data$final_yoy_pct) |
            (.data$estimated_yoy_pct == 0 & .data$final_yoy_pct == 0),
          NA
        )
      ) %>%
      dplyr::select(
        "iso2", "fuel", "sector", "yoy_trend_error_pp", "trend_direction_agree"
      )

    scores <- scores %>%
      dplyr::select(-"yoy_trend_error_pp", -"trend_direction_agree") %>%
      dplyr::left_join(yoy, by = c("iso2", "fuel", "sector"))
  }

  scores
}


.nowcast_accuracy_score_vintage_layer <- function(
  estimated_monthly,
  final_monthly,
  periods,
  version,
  layer_id,
  source_id,
  vintage_date
) {
  estimated_monthly <- .nowcast_accuracy_normalise_monthly_co2(estimated_monthly)
  final_monthly <- .nowcast_accuracy_normalise_monthly_co2(final_monthly)
  dplyr::bind_rows(lapply(seq_len(nrow(periods)), function(i) {
    .nowcast_accuracy_score_period(
      estimated_monthly = estimated_monthly,
      final_monthly = final_monthly,
      period = periods[i, , drop = FALSE],
      version = version,
      layer_id = layer_id,
      source_id = source_id,
      vintage_date = vintage_date
    )
  }))
}


.nowcast_accuracy_equal_vintage_summary <- function(scores) {
  scores %>%
    dplyr::group_by(
      .data$version, .data$layer_id, .data$source_id, .data$period_id,
      .data$period_kind, .data$iso2, .data$fuel, .data$sector
    ) %>%
    dplyr::summarise(
      n_vintages = dplyr::n_distinct(.data$vintage_date),
      median_ae_mt = stats::median(.data$absolute_error_mt, na.rm = TRUE),
      median_relative_ae_pct = stats::median(
        .data$relative_absolute_error_pct,
        na.rm = TRUE
      ),
      mean_signed_error_mt = mean(.data$signed_error_mt, na.rm = TRUE),
      vintage_spread_ae_mt = stats::IQR(.data$absolute_error_mt, na.rm = TRUE),
      mean_coverage_frac = mean(.data$coverage_frac, na.rm = TRUE),
      n_missing_final = sum(.data$missing_final, na.rm = TRUE),
      trend_direction_agree_frac = mean(.data$trend_direction_agree, na.rm = TRUE),
      median_yoy_trend_error_pp = stats::median(
        .data$yoy_trend_error_pp,
        na.rm = TRUE
      ),
      .groups = "drop"
    )
}


.nowcast_accuracy_compare_versions <- function(
  summaries,
  base_version = "master",
  target_version = "pr"
) {
  keys <- c("layer_id", "source_id", "period_id", "period_kind", "iso2", "fuel", "sector")
  metric_cols <- c(
    "n_vintages", "median_ae_mt", "median_relative_ae_pct", "mean_signed_error_mt",
    "vintage_spread_ae_mt", "mean_coverage_frac", "trend_direction_agree_frac",
    "median_yoy_trend_error_pp"
  )
  present <- intersect(metric_cols, names(summaries))
  base <- summaries %>%
    dplyr::filter(.data$version == base_version) %>%
    dplyr::select(dplyr::all_of(c(keys, present)))
  names(base)[names(base) %in% present] <- paste0(
    names(base)[names(base) %in% present],
    "_base"
  )
  target <- summaries %>%
    dplyr::filter(.data$version == target_version) %>%
    dplyr::select(dplyr::all_of(c(keys, present)))
  names(target)[names(target) %in% present] <- paste0(
    names(target)[names(target) %in% present],
    "_target"
  )

  dplyr::full_join(base, target, by = keys) %>%
    dplyr::mutate(
      delta_ae_mt = .data$median_ae_mt_target - .data$median_ae_mt_base,
      delta_signed_error_mt = .data$mean_signed_error_mt_target -
        .data$mean_signed_error_mt_base,
      ae_outcome = dplyr::case_when(
        is.na(.data$median_ae_mt_target) | is.na(.data$median_ae_mt_base) ~ NA_character_,
        .data$delta_ae_mt < -NOWCAST_ACCURACY_AE_TIE_TOLERANCE ~ "improved",
        .data$delta_ae_mt > NOWCAST_ACCURACY_AE_TIE_TOLERANCE ~ "worsened",
        TRUE ~ "same"
      )
    )
}


.nowcast_accuracy_coverage_match <- function(scores, base_version = "master",
                                             target_version = "pr") {
  series_keys <- c(
    "layer_id", "source_id", "vintage_date", "period_id",
    "iso2", "fuel", "sector"
  )
  base <- scores %>%
    dplyr::filter(.data$version == base_version) %>%
    dplyr::distinct(dplyr::across(dplyr::all_of(series_keys)))
  target <- scores %>%
    dplyr::filter(.data$version == target_version) %>%
    dplyr::distinct(dplyr::across(dplyr::all_of(series_keys)))

  list(
    n_base = nrow(base),
    n_target = nrow(target),
    n_shared = nrow(dplyr::inner_join(base, target, by = series_keys)),
    n_base_only = nrow(dplyr::anti_join(base, target, by = series_keys)),
    n_target_only = nrow(dplyr::anti_join(target, base, by = series_keys)),
    same_vintages = setequal(
      unique(as.character(base$vintage_date)),
      unique(as.character(target$vintage_date))
    ),
    same_series = nrow(dplyr::anti_join(base, target, by = series_keys)) == 0 &&
      nrow(dplyr::anti_join(target, base, by = series_keys)) == 0
  )
}


.nowcast_accuracy_outcome_counts <- function(compared, layer_id = "final") {
  rows <- compared %>%
    dplyr::filter(.data$layer_id == layer_id, .data$source_id == NOWCAST_ACCURACY_PRIMARY_SOURCE)
  list(
    vintages_improved = rows %>%
      dplyr::filter(.data$ae_outcome == "improved") %>%
      dplyr::distinct(.data$period_id, .data$iso2, .data$fuel, .data$sector) %>%
      nrow(),
    series_improved = sum(rows$ae_outcome == "improved", na.rm = TRUE),
    series_worsened = sum(rows$ae_outcome == "worsened", na.rm = TRUE),
    series_same = sum(rows$ae_outcome == "same", na.rm = TRUE)
  )
}


.nowcast_accuracy_eligible_vintages <- function(
  candidate_month_ends,
  final_months,
  min_final_months = 1L
) {
  candidate_month_ends <- sort(unique(as.Date(candidate_month_ends)))
  final_months <- unique(as.Date(final_months))
  keep <- vapply(candidate_month_ends, function(vintage_date) {
    vintage_month <- .nowcast_accuracy_month_starts(vintage_date)
    estimated <- rev(seq.Date(
      vintage_month,
      by = "-1 month",
      length.out = NOWCAST_ACCURACY_N_RECENT_MONTHS
    ))
    periods <- .nowcast_accuracy_scored_periods(vintage_date, estimated)
    scored <- unique(as.Date(unlist(periods$months)))
    sum(scored %in% final_months) >= max(min_final_months, length(scored))
  }, logical(1))
  candidate_month_ends[keep]
}


.nowcast_accuracy_candidate_month_ends <- function(final_months, min_date = as.Date("2020-01-31")) {
  final_months <- sort(unique(as.Date(final_months)))
  if (length(final_months) == 0) {
    return(as.Date(character()))
  }
  start <- max(
    .nowcast_accuracy_month_starts(min_date),
    min(.nowcast_accuracy_month_starts(final_months))
  )
  end <- max(.nowcast_accuracy_month_starts(final_months))
  .nowcast_accuracy_month_ends(seq.Date(start, end, by = "month"))
}


.nowcast_accuracy_select_vintages <- function(
  final_months,
  as_of,
  min_date = as.Date("2020-01-31"),
  ci_fraction = NOWCAST_ACCURACY_CI_FRACTION,
  include_locked = FALSE
) {
  candidates <- .nowcast_accuracy_candidate_month_ends(final_months, min_date = min_date)
  eligible <- .nowcast_accuracy_eligible_vintages(candidates, final_months)
  assignment <- .nowcast_accuracy_assign_holdout(eligible)
  ci_pool <- assignment$vintage_date[assignment$set == "ci_pool"]
  locked <- assignment$vintage_date[assignment$set == "locked"]
  selected <- if (isTRUE(include_locked)) {
    locked
  } else {
    .nowcast_accuracy_select_ci_vintages(ci_pool, fraction = ci_fraction)
  }
  list(
    as_of = as.Date(as_of),
    eligible = eligible,
    assignment = assignment,
    ci_pool = ci_pool,
    locked = locked,
    selected = selected,
    holdout_rule = nowcast_accuracy_holdout_rule()
  )
}


.nowcast_accuracy_reference_identity <- function(
  as_of,
  sources,
  final_months,
  coverage
) {
  payload <- list(
    as_of = as.character(as.Date(as_of)),
    sources = sort(unique(as.character(sources))),
    final_months = sort(unique(as.character(as.Date(final_months)))),
    n_series = coverage$n_series,
    n_iso2 = coverage$n_iso2
  )
  digest::digest(payload, algo = "sha256")
}


.nowcast_accuracy_coverage_from_final <- function(final_monthly) {
  final_monthly <- .nowcast_accuracy_normalise_monthly_co2(final_monthly)
  list(
    n_series = dplyr::n_distinct(
      paste(final_monthly$iso2, final_monthly$fuel, final_monthly$sector)
    ),
    n_iso2 = dplyr::n_distinct(final_monthly$iso2),
    n_months = dplyr::n_distinct(final_monthly$date),
    iso2 = sort(unique(final_monthly$iso2)),
    fuels = sort(unique(final_monthly$fuel)),
    sectors = sort(unique(final_monthly$sector))
  )
}
