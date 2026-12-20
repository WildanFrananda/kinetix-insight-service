testthat::test_that("demand features obey point-in-time lags and Indonesian calendar flags", {
  hist <- as.double(seq_len(35L))
  row_harbolnas <- build_demand_feature_row(
    history_units = hist,
    forecast_date = "2026-11-11",
    category_slug = "electronics",
    unit_price_idr = 500000.0,
    discount_rate = 0.25,
    is_flash_sale = TRUE,
    horizon_day = 1L
  )

  testthat::expect_equal(ncol(row_harbolnas), length(demand_feature_names()))
  testthat::expect_equal(unname(row_harbolnas[1L, "lag_1"]), 35.0)
  testthat::expect_equal(unname(row_harbolnas[1L, "lag_7"]), 29.0)
  testthat::expect_equal(unname(row_harbolnas[1L, "lag_28"]), 8.0)
  testthat::expect_equal(unname(row_harbolnas[1L, "is_harbolnas"]), 1.0)
  testthat::expect_equal(unname(row_harbolnas[1L, "is_twin_date"]), 0.0)
  testthat::expect_equal(unname(row_harbolnas[1L, "is_flash_sale"]), 1.0)
  testthat::expect_equal(unname(row_harbolnas[1L, "category_id"]), 3.0)

  row_payday <- build_demand_feature_row(
    history_units = hist,
    forecast_date = "2026-04-27",
    category_slug = "apparel",
    unit_price_idr = 180000.0
  )
  testthat::expect_equal(unname(row_payday[1L, "is_payday"]), 1.0)
  testthat::expect_equal(unname(row_payday[1L, "is_harbolnas"]), 0.0)

  row_ramadan <- build_demand_feature_row(
    history_units = hist,
    forecast_date = "2026-03-10",
    category_slug = "grocery-beverages",
    unit_price_idr = 68000.0
  )
  testthat::expect_equal(unname(row_ramadan[1L, "is_ramadan"]), 1.0)
  testthat::expect_equal(unname(row_ramadan[1L, "is_lebaran"]), 0.0)
})

testthat::test_that("seasonal naive and ETS baselines produce monotone non-negative bands and gate checks work", {
  hist <- rep(c(4.0, 5.0, 5.0, 6.0, 7.0, 9.0, 8.0), 5L)
  sn <- predict_demand_seasonal_naive(hist, horizon_days = 7L)
  ets <- predict_demand_ets(hist, horizon_days = 7L)

  testthat::expect_equal(length(sn$median), 7L)
  testthat::expect_equal(length(ets$median), 7L)
  testthat::expect_true(all(sn$lower >= 0.0 & sn$lower <= sn$median & sn$median <= sn$upper))
  testthat::expect_true(all(ets$lower >= 0.0 & ets$lower <= ets$median & ets$median <= ets$upper))

  gold <- c(4.0, 5.0, 5.0, 6.0, 7.0, 9.0, 8.0)
  m_good <- evaluate_demand_predictions(gold, gold - 0.5, gold + 0.1, gold + 0.5)
  m_bad_sn <- evaluate_demand_predictions(gold, gold - 3.0, gold + 2.5, gold + 3.0)
  m_bad_ets <- evaluate_demand_predictions(gold, gold - 2.5, gold + 2.0, gold + 2.5)

  testthat::expect_true(passes_b1_promotion_gate(m_good, m_bad_sn, m_bad_ets))
  testthat::expect_false(passes_b1_promotion_gate(m_bad_sn, m_good, m_bad_ets))
})

testthat::test_that("demand scoring service answers UNSCORED on empty input or unavailable slot", {
  svc <- new_demand_scoring_service()

  res_empty <- score_demand_forecast(
    svc,
    sku = "",
    category_slug = "apparel",
    horizon_days = 7L,
    recent_daily_units = c(1.0, 2.0),
    start_date = "2026-12-01"
  )
  testthat::expect_equal(res_empty@outcome@name, "UNSCORED")
  testthat::expect_equal(res_empty@unscored_reason@name, "EMPTY_INPUT")

  res_unavail <- score_demand_forecast(
    svc,
    sku = "KXS-00-00001",
    category_slug = "apparel",
    horizon_days = 7L,
    recent_daily_units = c(1.0, 2.0, 3.0),
    start_date = "2026-12-01"
  )
  testthat::expect_equal(res_unavail@outcome@name, "UNSCORED")
  testthat::expect_equal(res_unavail@unscored_reason@name, "MODEL_UNAVAILABLE")
})
