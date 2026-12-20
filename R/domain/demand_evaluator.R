evaluate_demand_predictions <- function(gold_units, lower_units, median_units, upper_units) {
  n <- length(gold_units)
  if (n == 0L || length(lower_units) != n || length(median_units) != n || length(upper_units) != n) {
    stop("demand prediction vectors must have equal non-zero length")
  }

  y_true <- pmax(0.0, as.double(gold_units))
  y_lo <- pmax(0.0, as.double(lower_units))
  y_md <- pmax(y_lo, as.double(median_units))
  y_hi <- pmax(y_md, as.double(upper_units))

  abs_err <- abs(y_true - y_md)
  mae <- mean(abs_err)
  rmse <- sqrt(mean((y_true - y_md)^2))
  denom <- sum(y_true)
  wape <- if (denom > 0.0) sum(abs_err) / denom else mae

  pb10 <- pinball_loss(y_true, y_lo, 0.10)
  pb50 <- pinball_loss(y_true, y_md, 0.50)
  pb90 <- pinball_loss(y_true, y_hi, 0.90)
  mean_pb <- (pb10 + pb50 + pb90) / 3.0
  cov80 <- mean(y_true >= y_lo & y_true <= y_hi)

  return(
    new_demand_eval_metrics(
      sample_count = n,
      wape = wape,
      mae = mae,
      rmse = rmse,
      pinball_q10 = pb10,
      pinball_q50 = pb50,
      pinball_q90 = pb90,
      mean_pinball_loss = mean_pb,
      coverage_80 = cov80
    )
  )
}

passes_b1_promotion_gate <- function(model_metrics, seasonal_naive_metrics, ets_metrics) {
  if (
    !inherits(model_metrics, "demand_eval_metrics") ||
      !inherits(seasonal_naive_metrics, "demand_eval_metrics") ||
      !inherits(ets_metrics, "demand_eval_metrics")
  ) {
    stop("all metrics arguments must be demand_eval_metrics")
  }

  beats_pinball <- (model_metrics@mean_pinball_loss < seasonal_naive_metrics@mean_pinball_loss) &&
    (model_metrics@mean_pinball_loss < ets_metrics@mean_pinball_loss)
  beats_wape <- (model_metrics@wape < seasonal_naive_metrics@wape) &&
    (model_metrics@wape < ets_metrics@wape)
  healthy_coverage <- model_metrics@coverage_80 >= 0.65

  return(beats_pinball && beats_wape && healthy_coverage)
}
