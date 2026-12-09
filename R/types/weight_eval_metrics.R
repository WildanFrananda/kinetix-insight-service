weight_eval_metrics_class <- S7::new_class(
  "weight_eval_metrics",
  package = NULL,
  properties = list(
    sample_count = S7::class_integer,
    pinball_q10 = S7::class_double,
    pinball_q50 = S7::class_double,
    pinball_q90 = S7::class_double,
    mean_pinball_loss = S7::class_double,
    mae_log1p = S7::class_double,
    median_ape = S7::class_double,
    coverage_80 = S7::class_double
  ),
  validator = function(self) {
    if (length(self@sample_count) != 1L || is.na(self@sample_count) || self@sample_count < 0L) {
      return("sample_count must be a non-negative integer scalar")
    }
    scalars <- c(
      self@pinball_q10,
      self@pinball_q50,
      self@pinball_q90,
      self@mean_pinball_loss,
      self@mae_log1p,
      self@median_ape,
      self@coverage_80
    )
    if (length(scalars) != 7L || any(!is.finite(scalars))) {
      return("all weight metric values must be finite numeric scalars")
    }
    return(NULL)
  }
)

new_weight_eval_metrics <- function(
  sample_count,
  pinball_q10,
  pinball_q50,
  pinball_q90,
  mean_pinball_loss,
  mae_log1p,
  median_ape,
  coverage_80
) {
  if (!is.numeric(sample_count) || length(sample_count) != 1L || sample_count < 0) {
    stop("sample_count must be a non-negative numeric scalar")
  }

  return(
    weight_eval_metrics_class(
      sample_count = as.integer(sample_count),
      pinball_q10 = as.double(pinball_q10),
      pinball_q50 = as.double(pinball_q50),
      pinball_q90 = as.double(pinball_q90),
      mean_pinball_loss = as.double(mean_pinball_loss),
      mae_log1p = as.double(mae_log1p),
      median_ape = as.double(median_ape),
      coverage_80 = as.double(coverage_80)
    )
  )
}
