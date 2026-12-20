predict_demand_seasonal_naive <- function(history_units, horizon_days = 7L, season_period = 7L) {
  hist_clean <- pmax(0.0, as.double(history_units))
  n <- length(hist_clean)
  h <- max(1L, as.integer(horizon_days))
  period <- max(1L, as.integer(season_period))

  if (n == 0L || any(!is.finite(hist_clean))) {
    stop("history_units must be a non-empty finite numeric vector")
  }

  resid_sd <- if (n > period) {
    diffs <- hist_clean[(period + 1L):n] - hist_clean[seq_len(n - period)]
    sqrt(mean(diffs^2))
  } else if (n > 1L) {
    sqrt(mean((hist_clean - mean(hist_clean))^2))
  } else {
    max(0.25, hist_clean[[1L]] * 0.35)
  }

  p50 <- numeric(h)
  p10 <- numeric(h)
  p90 <- numeric(h)
  for (step in seq_len(h)) {
    offset <- ((step - 1L) %% period)
    idx <- n - period + 1L + offset
    val <- if (idx >= 1L && idx <= n) hist_clean[[idx]] else hist_clean[[n]]
    p50[[step]] <- max(0.0, val)
    p10[[step]] <- max(0.0, val - 1.28155 * resid_sd)
    p90[[step]] <- max(p50[[step]], val + 1.28155 * resid_sd)
  }

  return(
    list(
      lower = p10,
      median = p50,
      upper = p90
    )
  )
}

predict_demand_ets <- function(
  history_units,
  horizon_days = 7L,
  alpha = 0.25,
  gamma = 0.15,
  season_period = 7L
) {
  hist_clean <- pmax(0.0, as.double(history_units))
  n <- length(hist_clean)
  h <- max(1L, as.integer(horizon_days))
  period <- max(1L, as.integer(season_period))

  if (n == 0L || any(!is.finite(hist_clean))) {
    stop("history_units must be a non-empty finite numeric vector")
  }

  level <- mean(hist_clean[seq_len(min(n, period))])
  seasonal <- rep(0.0, period)
  if (n >= period) {
    for (j in seq_len(period)) {
      seasonal[[j]] <- hist_clean[[j]] - level
    }
  }

  sq_err <- 0.0
  err_n <- 0L
  for (t in seq_len(n)) {
    s_idx <- ((t - 1L) %% period) + 1L
    fitted <- max(0.0, level + seasonal[[s_idx]])
    err <- hist_clean[[t]] - fitted
    if (t > period) {
      sq_err <- sq_err + err^2
      err_n <- err_n + 1L
    }
    prev_level <- level
    level <- max(0.0, alpha * (hist_clean[[t]] - seasonal[[s_idx]]) + (1.0 - alpha) * prev_level)
    seasonal[[s_idx]] <- gamma * (hist_clean[[t]] - level) + (1.0 - gamma) * seasonal[[s_idx]]
  }

  sigma <- if (err_n > 0L) sqrt(sq_err / as.double(err_n)) else max(0.25, level * 0.35)

  p50 <- numeric(h)
  p10 <- numeric(h)
  p90 <- numeric(h)
  for (step in seq_len(h)) {
    s_idx <- ((n + step - 1L) %% period) + 1L
    pred <- max(0.0, level + seasonal[[s_idx]])
    scale_h <- sqrt(1.0 + 0.08 * as.double(step - 1L))
    p50[[step]] <- pred
    p10[[step]] <- max(0.0, pred - 1.28155 * sigma * scale_h)
    p90[[step]] <- max(pred, pred + 1.28155 * sigma * scale_h)
  }

  return(
    list(
      lower = p10,
      median = p50,
      upper = p90
    )
  )
}
