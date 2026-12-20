demand_feature_names <- function() {
  return(
    c(
      "lag_1",
      "lag_7",
      "lag_14",
      "lag_28",
      "roll_mean_7",
      "roll_sd_7",
      "roll_mean_28",
      "roll_zero_rate_28",
      "roll_max_28",
      "trend_7_vs_28",
      "day_of_week",
      "is_weekend",
      "is_payday",
      "is_twin_date",
      "is_harbolnas",
      "is_ramadan",
      "is_lebaran",
      "category_id",
      "log_price_idr",
      "discount_rate",
      "is_flash_sale",
      "horizon_day"
    )
  )
}

indonesian_calendar_flags <- function(date_str) {
  parsed <- as.Date(as.character(date_str), format = "%Y-%m-%d")
  if (is.na(parsed)) {
    stop(sprintf("invalid ISO date string: %s", as.character(date_str)))
  }

  month_num <- as.integer(format(parsed, "%m"))
  day_num <- as.integer(format(parsed, "%d"))
  iso_wday <- as.integer(format(parsed, "%u"))
  day_of_week <- as.double(iso_wday - 1L)
  is_weekend <- as.double(iso_wday >= 6L)
  is_payday <- as.double(day_num >= 25L || day_num <= 2L)
  is_harbolnas <- as.double((month_num == 11L && day_num == 11L) || (month_num == 12L && day_num == 12L))
  is_twin_date <- as.double(is_harbolnas == 0.0 && month_num == day_num && month_num >= 2L && month_num <= 10L)

  ramadan_start <- as.Date("2026-02-18")
  ramadan_end <- as.Date("2026-03-19")
  lebaran_start <- as.Date("2026-03-20")
  lebaran_end <- as.Date("2026-03-25")
  is_ramadan <- as.double(parsed >= ramadan_start && parsed <= ramadan_end)
  is_lebaran <- as.double(parsed >= lebaran_start && parsed <= lebaran_end)

  return(
    list(
      day_of_week = day_of_week,
      is_weekend = is_weekend,
      is_payday = is_payday,
      is_twin_date = is_twin_date,
      is_harbolnas = is_harbolnas,
      is_ramadan = is_ramadan,
      is_lebaran = is_lebaran
    )
  )
}

safe_history_lag <- function(history, lag_k) {
  n <- length(history)
  if (n == 0L) {
    return(0.0)
  }
  idx <- n - as.integer(lag_k) + 1L
  if (idx < 1L) {
    return(as.double(history[[1L]]))
  }
  return(as.double(history[[idx]]))
}

safe_tail_window <- function(history, width) {
  n <- length(history)
  if (n == 0L) {
    return(0.0)
  }
  start_idx <- max(1L, n - as.integer(width) + 1L)
  return(as.double(history[start_idx:n]))
}

build_demand_feature_row <- function(
  history_units,
  forecast_date,
  category_slug,
  unit_price_idr,
  discount_rate = 0.0,
  is_flash_sale = FALSE,
  horizon_day = 1L
) {
  hist_clean <- pmax(0.0, as.double(history_units))
  if (length(hist_clean) == 0L || any(!is.finite(hist_clean))) {
    stop("history_units must be a non-empty finite numeric vector")
  }

  cal <- indonesian_calendar_flags(forecast_date)
  w7 <- safe_tail_window(hist_clean, 7L)
  w28 <- safe_tail_window(hist_clean, 28L)
  mean7 <- mean(w7)
  sd7 <- if (length(w7) > 1L) sqrt(mean((w7 - mean7)^2)) else 0.0
  mean28 <- mean(w28)
  zero_rate28 <- mean(w28 <= 0.0)
  max28 <- max(w28)
  trend <- (mean7 + 0.05) / (mean28 + 0.05)

  cat_id <- category_slug_to_id(category_slug)
  price_val <- max(0.0, as.double(unit_price_idr))
  disc_val <- max(0.0, min(1.0, as.double(discount_rate)))
  flash_val <- as.double(isTRUE(is_flash_sale))

  row_vec <- c(
    safe_history_lag(hist_clean, 1L),
    safe_history_lag(hist_clean, 7L),
    safe_history_lag(hist_clean, 14L),
    safe_history_lag(hist_clean, 28L),
    mean7,
    sd7,
    mean28,
    zero_rate28,
    max28,
    trend,
    cal$day_of_week,
    cal$is_weekend,
    cal$is_payday,
    cal$is_twin_date,
    cal$is_harbolnas,
    cal$is_ramadan,
    cal$is_lebaran,
    as.double(cat_id),
    log1p(price_val),
    disc_val,
    flash_val,
    as.double(max(1L, as.integer(horizon_day)))
  )

  mat <- matrix(row_vec, nrow = 1L)
  colnames(mat) <- demand_feature_names()
  return(mat)
}
