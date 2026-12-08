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
  scalars <- c(
    pinball_q10,
    pinball_q50,
    pinball_q90,
    mean_pinball_loss,
    mae_log1p,
    median_ape,
    coverage_80
  )
  if (!is.numeric(sample_count) || length(sample_count) != 1L || sample_count < 0) {
    stop("sample_count must be a non-negative numeric scalar")
  }

  if (!is.numeric(scalars) || any(!is.finite(scalars))) {
    stop("all weight metric values must be finite numeric scalars")
  }

  return(
    structure(
      list(
        sample_count = as.integer(sample_count),
        pinball_q10 = as.double(pinball_q10),
        pinball_q50 = as.double(pinball_q50),
        pinball_q90 = as.double(pinball_q90),
        mean_pinball_loss = as.double(mean_pinball_loss),
        mae_log1p = as.double(mae_log1p),
        median_ape = as.double(median_ape),
        coverage_80 = as.double(coverage_80)
      ),
      class = "weight_eval_metrics"
    )
  )
}
