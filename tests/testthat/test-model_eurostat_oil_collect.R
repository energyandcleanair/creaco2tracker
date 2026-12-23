library(testthat)

test_that("collect_oil queries yearly oil data once per oil SIEC code", {
  yearly_calls <- list()

  monthly_stub <- tibble::tibble(
    geo = "DE",
    siec = "TOTAL",
    nrg_bal = "GID_OBS",
    time = as.Date("2024-01-01"),
    values = 1,
    unit = "TJ"
  )
  yearly_stub <- tibble::tibble(
    siec = "TOTAL",
    nrg_bal = "GID_OBS",
    time = as.Date("2023-01-01"),
    values = 1,
    unit = "TJ"
  )

  local_mocked_bindings(
    get_eurostat_from_code = function(code, use_cache = FALSE, filters = NULL, ...) {
      if (identical(code, "nrg_cb_oil")) {
        yearly_calls[[length(yearly_calls) + 1]] <<- filters$siec
        return(yearly_stub)
      }

      if (identical(code, "nrg_cb_oilm")) {
        return(monthly_stub)
      }

      stop("unexpected code")
    },
    fill_oil_non_energy_use_yearly = function(x) x,
    fill_gid_obs_with_gid_cal = function(x) x,
    fill_oil_non_energy_use_monthly = function(yearly, monthly) monthly,
    add_oil_transport = function(monthly, yearly) monthly,
    add_iso2 = function(x) dplyr::mutate(x, iso2 = "DE"),
    .package = "creaco2tracker"
  )

  out <- collect_oil(use_cache = FALSE)

  expect_equal(length(yearly_calls), 11)
  expect_setequal(
    unlist(yearly_calls),
    c(
      SIEC_OIL_PRODUCTS,
      SIEC_CRUDE_OIL,
      SIEC_ROAD_DIESEL,
      SIEC_MOTOR_GASOLINE_XBIO,
      SIEC_HEATING_GASOIL,
      SIEC_FUEL_OIL,
      SIEC_GASOIL_DIESEL,
      SIEC_KEROSENE_XBIO,
      SIEC_AVIATION_GASOLINE,
      SIEC_BIOGASOLINE,
      SIEC_BIODIESEL
    )
  )
  expect_named(out, c("monthly", "yearly"))
})

test_that("oil observation balances include reported aviation and exclude calculated deliveries", {
  dates <- as.Date(c("2026-08-01", "2026-09-01"))
  monthly <- tibble::tibble(
    geo = "EU27_2020", siec = c(rep(SIEC_OIL_PRODUCTS, 3), SIEC_KEROSENE_XBIO),
    unit = EUROSTAT_UNIT_THOUSAND_TONNES,
    nrg_bal = c("GID_OBS", "GID_OBS", "GID_CAL", "INTAVI_E"),
    time = dates[c(1, 2, 2, 2)], values = c(80, 0, 90, 10)
  )
  local_mocked_bindings(
    get_eurostat_from_code = function(code, ...) {
      if (code == "nrg_cb_oilm") monthly else monthly[1, ]
    },
    fill_oil_non_energy_use_yearly = identity,
    fill_oil_non_energy_use_monthly = function(yearly, monthly) monthly,
    add_oil_transport = function(monthly, yearly) monthly,
    add_iso2 = function(x) dplyr::mutate(x, iso2 = "EU")
  )

  result <- collect_oil()$monthly
  expect_equal(result$values[result$nrg_bal == "GID_OBS"], c(80, 90))
  expect_equal(
    select(attr(result, "eu_reported_balances"), time, nrg_bal),
    tibble(time = dates, nrg_bal = c("GID_OBS", "INTAVI_E"))
  )
})
