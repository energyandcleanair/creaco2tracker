#' Get daily CO2 emissions from EUROSTAT, ENTSOG and ENTSOE data.
#'
#' @param diagnostics_folder Directory for diagnostics and plots. NULL disables them.
#' @param use_cache Reuse original fetched inputs regardless of age and cache missing inputs.
#'   When FALSE, fetch fresh inputs without reading or updating the persistent cache.
#' @param iso2s ISO2 region codes retained in the result.
#' @param downscale_daily Whether to downscale monthly estimates to daily emissions.
#' @param min_year Optional first year retained in the result.
#' @param date_to End date for filtering data (YYYY-MM-DD). If NULL, no upper date filter is
#' applied.
#' @param ncv_source iea, iea_shared, ipcc
#' @param fill_mode one of "missing", "overwrite", or "ratio". Default is "missing".
#' @param downscale_cut_latest_days Number of latest days removed during daily downscaling.
#' @param correct_gas_demand_to_eurostat Whether to scale gas demand to Eurostat consumption.
#' @param data_masking One of `DATA_MASKING_NONE` or
#'   `DATA_MASKING_HISTORICAL_DEFAULTS`, or a named masking config list in the
#'   same structure as `get_data_masking_config()`.
#'
#' @param artifacts_folder Optional new or empty directory for pipeline snapshots. NULL disables
#'   capture. Original fetched inputs retain their native formats; decoded inputs, key
#'   intermediates, reference tables and final results are Parquet. Filenames have ordered
#'   stage and substage prefixes, defined centrally in `PIPELINE_ARTIFACT_STAGES`.
#'   Capture includes inputs used by enabled diagnostics. No index, manifest or request
#'   metadata is written. A write failure stops the run and retains completed files.
#'
#' @return A table of CO2 emissions. Artifact capture does not alter the returned table.
#' @export
#'
#' @examples
#' \dontrun{
#' co2 <- get_co2(use_cache = TRUE, artifacts_folder = "co2-snapshots")
#' }
get_co2 <- function(
  diagnostics_folder = "diagnostics",
  downscale_daily = TRUE,
  use_cache = FALSE,
  iso2s = get_eu_iso2s(include_eu = TRUE),
  min_year = NULL,
  date_to = today(),
  ncv_source = "iea",
  fill_mode = c("missing", "overwrite", "ratio"),
  downscale_cut_latest_days = 3,
  correct_gas_demand_to_eurostat = TRUE,
  data_masking = DATA_MASKING_NONE,
  artifacts_folder = NULL
) {
  restore_artifacts <- .pipeline_artifacts_start(artifacts_folder, use_cache)
  on.exit(restore_artifacts(), add = TRUE)
  run_started_at <- Sys.time()
  log_info(
    glue::glue(
      "START get_co2 (iso2s={length(iso2s)}, downscale_daily={downscale_daily}, use_cache={use_cache})"
    )
  )

  create_dir(diagnostics_folder)

  source_diagnostics_folder <- function(name) {
    if (is_null_or_empty(diagnostics_folder)) {
      NULL
    } else {
      file.path(diagnostics_folder, name)
    }
  }

  # Add buffer to date_to if downscaling daily
  if (downscale_daily && !is.null(date_to)) {
    date_to_cut <- as.Date(date_to) + downscale_cut_latest_days
  } else {
    date_to_cut <- date_to
  }

  data_masking <- .resolve_data_masking_config(
    data_masking = data_masking,
    reference_date = date_to
  )

  # Collect necessary data
  gas_demand <- log_timed_stage("get_gas_demand", {
    get_gas_demand(
      iso2s = iso2s,
      date_to = date_to_cut,
      correct_to_eurostat = correct_gas_demand_to_eurostat,
      use_cache = use_cache,
      diagnostics_folder = source_diagnostics_folder("gas_demand"),
      data_masking = data_masking
    )
  })

  pwr_generation <- log_timed_stage("get_power_generation", {
    get_power_generation(
      iso2s = iso2s,
      date_to = date_to_cut,
      use_cache = use_cache,
      diagnostics_folder = source_diagnostics_folder("power_generation"),
      data_masking = data_masking
    )
  })


  # Get fossil-fuel consumption based on Eurostat
  eurostat_cons <- log_timed_stage("get_eurostat_cons", {
    get_eurostat_cons(
      diagnostics_folder = source_diagnostics_folder("eurostat"),
      pwr_generation = pwr_generation,
      use_cache = use_cache,
      data_masking = data_masking
    )
  })

  # Get industrial production data from Eurostat
  eurostat_indprod <- log_timed_stage("get_eurostat_indprod", {
    get_eurostat_indprod(
      use_cache = use_cache,
      diagnostics_folder = source_diagnostics_folder("eurostat"),
      data_masking = data_masking
    )
  })

  # Compute CO2 emissions based on Eurostat fossil-fuel consumption/oxydation
  eurostat_cons <- coal_prepare_total_forecasts(
    eurostat_cons, date_to, source_diagnostics_folder("eurostat")
  )
  .pipeline_snapshot(eurostat_cons, "consumption_prepared")
  co2_unprojected <- log_timed_stage("get_co2_from_eurostat_cons", {
    get_co2_from_eurostat_cons(
      eurostat_cons,
      ncv_source = ncv_source,
      diagnostics_folder = diagnostics_folder,
      use_cache = use_cache
    )
  })
  observation_protection <- eu_tail_observation_protection(
    attr(eurostat_cons, "eu_monthly_observations"), co2_unprojected, date_to
  )

  # Project and impute data until now using various methods
  # We need to have all EU countries there as some EU imputation
  # relies on its member states
  co2 <- log_timed_stage("project_until_now", {
    project_until_now(
      co2_unprojected,
      pwr_generation = pwr_generation,
      gas_demand = gas_demand,
      eurostat_indprod = eurostat_indprod,
      fill_mode = fill_mode,
      date_to = date_to
    )
  })

  if (!is_null_or_empty(diagnostics_folder)) {
    readr::write_csv(coal_projection_diagnostics(co2_unprojected, co2),
      file.path(diagnostics_folder, "coal_projection_provenance.csv"))
  }


  if (!is_null_or_empty(diagnostics_folder)) {
    log_timed_stage("diagnose_eu_vs_countries", {
      diagnose_eu_vs_countries(
        co2_unprojected = co2_unprojected,
        co2 = co2,
        pwr_generation = pwr_generation,
        eurostat_cons = eurostat_cons,
        diagnostics_folder = file.path(diagnostics_folder, "eu_vs_countries")
      )
    })
  }

  # Filter regions
  # Note: this need to be done after co2 estimates,
  # as all EU countries will be used to estimate weighted average NCVs
  co2 <- co2 %>%
    filter(iso2 %in% iso2s)

  .pipeline_snapshot(co2, "regions")

  # Downscale to daily data
  if (downscale_daily) {
    co2 <- log_timed_stage("downscale_daily", {
      downscale_daily(
        co2 = co2,
        pwr_generation = pwr_generation,
        gas_demand = gas_demand,
        cut_latest_days = downscale_cut_latest_days
      )
    })
  }

  # Resplit gas
  co2 <- split_gas_to_elec_others(co2)
  .pipeline_snapshot(co2, "gas_split")

  # Re-combine fuels e.g. peat goes to coal
  co2 <- recombine_fuels(co2)
  .pipeline_snapshot(co2, "fuels")
  fuel_completeness <- attr(co2, "fuel_completeness")

  # Ensure aggregate sector rows cannot coexist with disaggregated sector rows
  # before final fuel totals are calculated.
  co2 <- detotalise_co2(co2)
  .pipeline_snapshot(co2, "detotalised")

  # Add total
  co2 <- add_total_co2(co2)
  .pipeline_snapshot(co2, "totals")
  total_component_completeness <- attr(co2, "total_component_completeness")

  # Improve latest EU months using validated tail-estimate submodels.
  co2 <- stabilise_eu_tail_estimates(co2, observation_protection = observation_protection)
  .pipeline_snapshot(co2, "tail")
  if (!is_null_or_empty(diagnostics_folder)) {
    for (name in c("fuel_completeness", "total_component_completeness")) {
      diagnostic <- get(name)
      if (!is.null(diagnostic)) {
        readr::write_csv(diagnostic, file.path(diagnostics_folder, paste0(name, ".csv")))
      }
    }
    for (name in c("eu_tail_country_coverage", "eu_tail_observation_cutoffs", "eu_tail_adjustments")) {
      if (!is.null(attr(co2, name))) {
        readr::write_csv(attr(co2, name), file.path(diagnostics_folder, paste0(name, ".csv")))
      }
    }
  }

  # Validation
  log_timed_stage("validate_co2", {
    validate_co2(co2, diagnostics_folder = diagnostics_folder)
  })

  # Final tweaks
  co2 <- co2 %>%
    mutate(
      region = countrycode::countrycode(
        iso2,
        origin = "iso2c",
        destination = "country.name",
        custom_match = c("EU" = "EU")
      )
    ) %>%
    mutate(unit = "t") %>%
    filter(!is.na(date)) %>%
    {
      if (!is.null(min_year)) {
        filter(., year(date) >= min_year)
      } else {
        .
      }
    }

  run_ended_at <- Sys.time()
  total_elapsed_s <- as.numeric(difftime(run_ended_at, run_started_at, units = "secs"))
  log_info(glue::glue("DONE get_co2 ({round(total_elapsed_s, 2)}s)"))

  .pipeline_snapshot(co2, "final")
  return(co2)
}
