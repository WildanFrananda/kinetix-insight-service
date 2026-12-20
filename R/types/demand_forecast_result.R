demand_forecast_result_class <- S7::new_class(
  "demand_forecast_result",
  package = NULL,
  properties = list(
    outcome = S7::class_any,
    unscored_reason = S7::class_any,
    model_id = S7::class_character,
    model_version = S7::class_character,
    forecasts = S7::class_list,
    confidence = S7::class_double
  ),
  validator = function(self) {
    if (!inherits(self@outcome, "scoring_outcome")) {
      return("outcome must be a scoring_outcome")
    }
    if (!inherits(self@unscored_reason, "unscored_reason")) {
      return("unscored_reason must be an unscored_reason")
    }
    if (length(self@confidence) != 1L || !is.finite(self@confidence)) {
      return("confidence must be a finite numeric scalar")
    }
    if (identical(self@outcome@name, "SCORED") && length(self@forecasts) == 0L) {
      return("SCORED demand_forecast_result must contain at least one forecast point")
    }
    return(NULL)
  }
)

new_demand_forecast_result <- function(
  outcome,
  unscored_reason = new_unscored_reason("UNSPECIFIED"),
  model_id = "",
  model_version = "",
  forecasts = list(),
  confidence = 0.0
) {
  if (!is.list(forecasts)) {
    stop("forecasts must be a list of demand_forecast_point objects")
  }

  for (pt in forecasts) {
    if (!inherits(pt, "demand_forecast_point")) {
      stop("every element of forecasts must be a demand_forecast_point")
    }
  }

  if (!is.numeric(confidence) || length(confidence) != 1L || !is.finite(confidence)) {
    stop("confidence must be a finite numeric scalar")
  }

  return(
    demand_forecast_result_class(
      outcome = outcome,
      unscored_reason = unscored_reason,
      model_id = as.character(model_id),
      model_version = as.character(model_version),
      forecasts = forecasts,
      confidence = max(0.0, min(1.0, as.double(confidence)))
    )
  )
}
