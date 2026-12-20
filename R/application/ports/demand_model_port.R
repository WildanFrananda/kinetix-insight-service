assert_demand_model_port <- function(port) {
  required <- c("is_ready", "descriptor", "forecast_demand")
  if (!is.list(port) || !all(required %in% names(port))) {
    stop("demand model port must implement is_ready, descriptor, and forecast_demand")
  }

  for (fn_name in required) {
    if (!is.function(port[[fn_name]])) {
      stop(sprintf("demand model port member '%s' must be a function", fn_name))
    }
  }

  return(invisible(TRUE))
}
