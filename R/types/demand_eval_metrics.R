demand_eval_metrics_class <- S7::new_class(
  "demand_eval_metrics",
  package = NULL,
  properties = list(
    sample_count = S7::class_integer,
    wape = S7::class_double,
    mae = S7::class_double,
    rmse = S7::class_double,
    pinball_q10 = S7::class_double,
    pinball_q50 = S7::class_double,
    pinball_q90 = S7::class_double,
    mean_pinball_loss = S7::class_double,
    coverage_80 = S7::class_double
  ),
  validator = function(self) {
    if (length(self@sample_count) != 1L || is.na(self@sample_count) || self@sample_count < 1L) {
      return("sample_count must be a positive integer scalar")
    }
    scalars <- c(
      self@wape,
      self@mae,
      self@rmse,
      self@pinball_q10,
      self@pinball_q50,
      self@pinball_q90,
      self@mean_pinball_loss,
      self@coverage_80
    )
    if (any(!is.finite(scalars))) {
      return("all demand_eval_metrics numeric fields must be finite")
    }
    return(NULL)
  }
)

new_demand_eval_metrics <- function(
  sample_count,
  wape,
  mae,
  rmse,
  pinball_q10,
  pinball_q50,
  pinball_q90,
  mean_pinball_loss,
  coverage_80
) {
  return(
    demand_eval_metrics_class(
      sample_count = as.integer(sample_count),
      wape = as.double(wape),
      mae = as.double(mae),
      rmse = as.double(rmse),
      pinball_q10 = as.double(pinball_q10),
      pinball_q50 = as.double(pinball_q50),
      pinball_q90 = as.double(pinball_q90),
      mean_pinball_loss = as.double(mean_pinball_loss),
      coverage_80 = as.double(coverage_80)
    )
  )
}
