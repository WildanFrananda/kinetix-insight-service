demand_forecast_point_class <- S7::new_class(
  "demand_forecast_point",
  package = NULL,
  properties = list(
    day_offset = S7::class_integer,
    forecast_date = S7::class_character,
    lower_units = S7::class_double,
    median_units = S7::class_double,
    upper_units = S7::class_double
  ),
  validator = function(self) {
    if (length(self@day_offset) != 1L || is.na(self@day_offset) || self@day_offset < 1L) {
      return("day_offset must be a positive integer scalar")
    }
    if (length(self@forecast_date) != 1L || !nzchar(self@forecast_date)) {
      return("forecast_date must be a non-empty character scalar")
    }
    if (length(self@lower_units) != 1L || !is.finite(self@lower_units) || self@lower_units < 0.0) {
      return("lower_units must be a finite non-negative numeric scalar")
    }
    if (length(self@median_units) != 1L || !is.finite(self@median_units) || self@median_units < self@lower_units) {
      return("median_units must be >= lower_units")
    }
    if (length(self@upper_units) != 1L || !is.finite(self@upper_units) || self@upper_units < self@median_units) {
      return("upper_units must be >= median_units")
    }
    return(NULL)
  }
)

new_demand_forecast_point <- function(
  day_offset,
  forecast_date,
  lower_units,
  median_units,
  upper_units
) {
  vals <- c(lower_units, median_units, upper_units)
  if (!is.numeric(vals) || length(vals) != 3L || any(!is.finite(vals))) {
    stop("demand forecast bounds must be finite numeric scalars")
  }

  lo <- max(0.0, as.double(lower_units))
  md <- max(lo, as.double(median_units))
  hi <- max(md, as.double(upper_units))

  return(
    demand_forecast_point_class(
      day_offset = as.integer(day_offset),
      forecast_date = as.character(forecast_date),
      lower_units = lo,
      median_units = md,
      upper_units = hi
    )
  )
}
