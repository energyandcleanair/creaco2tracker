library(testthat)
library(dplyr)
library(tibble)

ns <- function(name) {
  getFromNamespace(name, "creaco2tracker")
}

fixture_monthly <- function(dates, iso2 = "EU", fuel = "total", sector = "all",
                            value = 1e6, extras = list()) {
  base <- tidyr::crossing(
    iso2 = iso2,
    date = as.Date(dates),
    fuel = fuel,
    sector = sector
  ) %>%
    mutate(
      estimate = "central",
      unit = "t",
      value = value
    )
  for (name in names(extras)) {
    base[[name]] <- extras[[name]]
  }
  base
}


test_that("holdout assignment is deterministic, stratified, and stable for new months", {
  starts <- seq.Date(as.Date("2020-01-01"), as.Date("2024-12-01"), by = "month")
  dates <- ns(".nowcast_accuracy_month_ends")(starts)
  assignment <- ns(".nowcast_accuracy_assign_holdout")(dates)

  expect_equal(
    assignment,
    ns(".nowcast_accuracy_assign_holdout")(dates)
  )
  expect_true(all(assignment$set %in% c("locked", "ci_pool")))
  locked_share <- mean(assignment$set == "locked")
  expect_true(locked_share > 0.05 && locked_share < 0.15)
  expect_setequal(assignment$quarter, 1:4)
  expect_true(n_distinct(assignment$year[assignment$set == "locked"]) >= 3)

  extra <- c(dates, as.Date("2025-01-31"))
  extended <- ns(".nowcast_accuracy_assign_holdout")(extra)
  original <- assignment %>% select(vintage_date, set)
  still <- extended %>%
    filter(vintage_date %in% original$vintage_date) %>%
    select(vintage_date, set)
  expect_equal(original, still)
})


test_that("CI vintage selection is deterministic and stratified by quarter", {
  pool <- as.Date(c(
    "2021-01-31", "2021-04-30", "2021-07-31", "2021-10-31",
    "2022-01-31", "2022-04-30", "2022-07-31", "2022-10-31",
    "2023-01-31", "2023-04-30", "2023-07-31", "2023-10-31",
    "2024-01-31", "2024-04-30", "2024-07-31", "2024-10-31"
  ))
  selected <- ns(".nowcast_accuracy_select_ci_vintages")(pool, fraction = 0.1)
  expect_equal(selected, ns(".nowcast_accuracy_select_ci_vintages")(pool, fraction = 0.1))
  expect_setequal(lubridate::quarter(selected), 1:4)
  expect_true(length(selected) >= 4)
  expect_true(length(selected) <= 8)
})


test_that("artifact lookup uses the stage parquet, not attribute snapshots", {
  root <- withr::local_tempdir()
  prefix <- unname(ns("PIPELINE_ARTIFACT_STAGES")[["get_co2_from_eurostat_cons"]])
  writeLines("attribute", file.path(root, paste0(prefix, "_coal_separate_projection.parquet")))
  writeLines("stage", file.path(root, paste0(prefix, ".parquet")))
  writeLines("prov", file.path(root, paste0(prefix, "_provenance.parquet")))
  path <- ns(".nowcast_accuracy_find_artifact")(root, "get_co2_from_eurostat_cons")
  expect_equal(basename(path), paste0(prefix, ".parquet"))
})


test_that("layer collection uses published final output, not tail-adjustment snapshots", {
  root <- withr::local_tempdir()
  unprojected_prefix <- unname(ns("PIPELINE_ARTIFACT_STAGES")[["get_co2_from_eurostat_cons"]])
  final_prefix <- unname(ns("PIPELINE_ARTIFACT_STAGES")[["final"]])
  unprojected <- fixture_monthly("2023-03-01", iso2 = "DE", fuel = "coal", sector = "electricity")
  separate <- fixture_monthly("1990-01-01", iso2 = "AT", fuel = "coal", sector = "electricity")
  published <- fixture_monthly("2023-03-01", iso2 = "DE", fuel = "coal", sector = "electricity",
                               value = 2.0e6)
  tail_adj <- fixture_monthly("2009-09-01", iso2 = "EU", fuel = "oil", sector = "all")
  arrow::write_parquet(unprojected, file.path(root, paste0(unprojected_prefix, ".parquet")))
  arrow::write_parquet(separate, file.path(root, paste0(unprojected_prefix, "_coal_separate_projection.parquet")))
  arrow::write_parquet(tail_adj, file.path(root, paste0(final_prefix, "_eu_tail_adjustments.parquet")))
  layers <- ns(".nowcast_accuracy_collect_layers_from_artifacts")(root, published)
  expect_equal(unique(layers$unprojected$iso2), "DE")
  expect_equal(unique(layers$final$iso2), "DE")
  known <- ns(".nowcast_accuracy_identify_final_months")(layers$unprojected, layers$final)
  expect_equal(nrow(known), 1)
  expect_equal(known$iso2, "DE")
})


test_that("final months keep published totals when Eurostat has no total fuel", {
  unprojected <- bind_rows(
    fixture_monthly("2023-03-01", iso2 = "EU", fuel = "coal", sector = "electricity"),
    fixture_monthly("2023-03-01", iso2 = "EU", fuel = "gas", sector = "all")
  )
  published <- bind_rows(
    unprojected,
    fixture_monthly("2023-03-01", iso2 = "EU", fuel = "total", sector = "all", value = 3e6),
    fixture_monthly("2023-04-01", iso2 = "EU", fuel = "total", sector = "all", value = 3e6)
  )
  known <- ns(".nowcast_accuracy_identify_final_months")(unprojected, published)
  totals <- known %>% filter(fuel == "total", sector == "all")
  expect_equal(nrow(totals), 1)
  expect_equal(totals$date, as.Date("2023-03-01"))
  expect_equal(totals$value_mt, 3)
})


test_that("monthly CO2 normalisation is idempotent for value_mt tables", {
  raw <- fixture_monthly("2023-03-01", value = 2e6)
  once <- ns(".nowcast_accuracy_normalise_monthly_co2")(raw, "final")
  twice <- ns(".nowcast_accuracy_normalise_monthly_co2")(once, "final")
  expect_equal(once$value_mt, 2)
  expect_equal(twice$value_mt, 2)
  expect_false("value" %in% names(once))

  known <- ns(".nowcast_accuracy_identify_final_months")(once, twice)
  expect_equal(nrow(known), 1)
  expect_equal(known$value_mt, 2)
  expect_true(known$is_final)
})


test_that("scoring math reports signed, absolute, and relative error in Mt CO2", {
  estimated <- fixture_monthly("2023-03-01", value = 2.2e6)
  final <- fixture_monthly("2023-03-01", value = 2.0e6)
  periods <- ns(".nowcast_accuracy_scored_periods")(
    as.Date("2023-03-31"),
    as.Date("2023-03-01")
  ) %>%
    filter(period_id == "recent_1")

  scores <- ns(".nowcast_accuracy_score_vintage_layer")(
    estimated_monthly = estimated,
    final_monthly = final,
    periods = periods,
    version = "pr",
    layer_id = "final",
    source_id = "tracker_reference",
    vintage_date = as.Date("2023-03-31")
  )

  expect_equal(scores$estimated_mt, 2.2)
  expect_equal(scores$final_mt, 2.0)
  expect_equal(scores$signed_error_mt, 0.2)
  expect_equal(scores$absolute_error_mt, 0.2)
  expect_equal(scores$relative_absolute_error_pct, 10)
  expect_equal(scores$coverage_frac, 1)
})


test_that("last full year and H1 include YoY trend error and direction agreement", {
  months <- seq.Date(as.Date("2022-01-01"), as.Date("2023-12-01"), by = "month")
  estimated <- bind_rows(
    fixture_monthly(months[lubridate::year(months) == 2022], value = 1.0e6),
    fixture_monthly(months[lubridate::year(months) == 2023], value = 1.1e6)
  )
  final <- bind_rows(
    fixture_monthly(months[lubridate::year(months) == 2022], value = 1.0e6),
    fixture_monthly(months[lubridate::year(months) == 2023], value = 1.2e6)
  )
  periods <- ns(".nowcast_accuracy_scored_periods")(
    as.Date("2023-12-31"),
    as.Date("2023-12-01")
  ) %>%
    filter(period_id == "last_full_year")

  scores <- ns(".nowcast_accuracy_score_vintage_layer")(
    estimated, final, periods, "pr", "final", "tracker_reference", as.Date("2023-12-31")
  )
  expect_true(is.finite(scores$yoy_trend_error_pp))
  expect_true(scores$yoy_trend_error_pp < 0)
  expect_true(isTRUE(scores$trend_direction_agree))
})


test_that("coverage matching detects shared and missing series", {
  scores <- tibble(
    version = c("master", "master", "pr", "pr", "pr"),
    layer_id = "final",
    source_id = "tracker_reference",
    vintage_date = as.Date("2023-03-31"),
    period_id = "recent_1",
    iso2 = c("EU", "DE", "EU", "DE", "FR"),
    fuel = "total",
    sector = "all"
  )
  coverage <- ns(".nowcast_accuracy_coverage_match")(scores)
  expect_false(coverage$same_series)
  expect_true(coverage$same_vintages)
  expect_equal(coverage$n_shared, 2)
  expect_equal(coverage$n_target_only, 1)
  expect_equal(coverage$n_base_only, 0)
})


test_that("version comparison treats smaller absolute error as an improvement", {
  summaries <- tibble(
    version = c("master", "pr", "master", "pr"),
    layer_id = "final",
    source_id = "tracker_reference",
    period_id = c("recent_1", "recent_1", "ytd", "ytd"),
    period_kind = "recent_month",
    iso2 = "EU",
    fuel = "total",
    sector = "all",
    n_vintages = 3L,
    median_ae_mt = c(1.0, 0.6, 2.0, 2.4),
    median_relative_ae_pct = 10,
    mean_signed_error_mt = c(0.1, -0.2, 0.3, 0.4),
    vintage_spread_ae_mt = 0.2,
    mean_coverage_frac = 1,
    trend_direction_agree_frac = NA_real_,
    median_yoy_trend_error_pp = NA_real_
  )
  compared <- ns(".nowcast_accuracy_compare_versions")(summaries)
  recent <- compared %>% filter(period_id == "recent_1")
  ytd <- compared %>% filter(period_id == "ytd")
  expect_equal(recent$ae_outcome, "improved")
  expect_equal(ytd$ae_outcome, "worsened")
  expect_equal(recent$delta_ae_mt, -0.4)
})


test_that("summary generation writes headline answers and required artifacts", {
  skip_if_not_installed("ggplot2")
  output_dir <- withr::local_tempdir()
  scores <- bind_rows(
    tibble(
      version = "master",
      layer_id = "final",
      source_id = "tracker_reference",
      vintage_date = as.Date("2023-03-31"),
      period_id = "recent_1",
      period_kind = "recent_month",
      period_label = "Recent month T-0",
      iso2 = "EU",
      fuel = "total",
      sector = "all",
      estimated_mt = 2.2,
      final_mt = 2.0,
      signed_error_mt = 0.2,
      absolute_error_mt = 0.2,
      relative_absolute_error_pct = 10,
      coverage_frac = 1,
      missing_final = FALSE,
      yoy_trend_error_pp = NA_real_,
      trend_direction_agree = NA
    ),
    tibble(
      version = "pr",
      layer_id = "final",
      source_id = "tracker_reference",
      vintage_date = as.Date("2023-03-31"),
      period_id = "recent_1",
      period_kind = "recent_month",
      period_label = "Recent month T-0",
      iso2 = "EU",
      fuel = "total",
      sector = "all",
      estimated_mt = 2.05,
      final_mt = 2.0,
      signed_error_mt = 0.05,
      absolute_error_mt = 0.05,
      relative_absolute_error_pct = 2.5,
      coverage_frac = 1,
      missing_final = FALSE,
      yoy_trend_error_pp = NA_real_,
      trend_direction_agree = NA
    )
  )
  for (period in c("ytd", "last_full_year", "last_full_h1")) {
    extra <- scores %>% filter(period_id == "recent_1")
    extra$period_id <- period
    extra$period_kind <- period
    extra$absolute_error_mt <- extra$absolute_error_mt + 9
    scores <- bind_rows(scores, extra)
  }

  reference <- list(
    as_of = "2026-12-22",
    identity = "abc123",
    sources = c("eurostat_oil_monthly"),
    coverage = list(n_series = 1, n_iso2 = 1, n_months = 1),
    scored_months_are_final = TRUE
  )
  result <- build_nowcast_accuracy_report(
    output_dir = output_dir,
    vintage_scores = scores,
    reference = reference,
    selected_vintages = as.Date("2023-03-31")
  )
  expect_true(file.exists(result$summary_md))
  summary <- paste(readLines(result$summary_md), collapse = "\n")
  expect_match(summary, "Published final-layer EU median AE")
  expect_match(summary, "recent month \\*\\*0.05 Mt\\*\\* \\(PR\\) vs \\*\\*0.20 Mt\\*\\*")
  expect_match(summary, "Did published final series get closer")
  expect_match(summary, "Coverage matched")
  expect_true(file.exists(file.path(output_dir, "series_scores.csv")))
  expect_true(file.exists(file.path(output_dir, "plots/eu_error_by_layer.png")))
})


test_that("nowcast accuracy driver exposes expected help commands", {
  script <- testthat::test_path("..", "..", "scripts", "nowcast_accuracy")
  output <- system2(script, "--help", stdout = TRUE, stderr = TRUE)
  expect_null(attr(output, "status"))
  expect_true(any(grepl("fetch", output, ignore.case = TRUE)))
  expect_true(any(grepl("collect-vintage", output, ignore.case = TRUE)))
  expect_true(any(grepl("score", output, ignore.case = TRUE)))
})
