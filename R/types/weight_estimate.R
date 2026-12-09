weight_estimate_class <- S7::new_class(
  "weight_estimate",
  package = NULL,
  properties = list(
    lower_grams = S7::class_integer,
    median_grams = S7::class_integer,
    upper_grams = S7::class_integer,
    confidence = S7::class_double
  ),
  validator = function(self) {
    if (length(self@lower_grams) != 1L || is.na(self@lower_grams) || self@lower_grams < 1L) {
      return("lower_grams must be a positive integer scalar")
    }
    if (length(self@median_grams) != 1L || is.na(self@median_grams) || self@median_grams < self@lower_grams) {
      return("median_grams must be >= lower_grams")
    }
    if (length(self@upper_grams) != 1L || is.na(self@upper_grams) || self@upper_grams < self@median_grams) {
      return("upper_grams must be >= median_grams")
    }
    if (length(self@confidence) != 1L || !is.finite(self@confidence)) {
      return("confidence must be a finite numeric scalar")
    }
    return(NULL)
  }
)

new_weight_estimate <- function(lower_grams, median_grams, upper_grams, confidence = 0.8) {
  vals <- c(lower_grams, median_grams, upper_grams)
  if (!is.numeric(vals) || length(vals) != 3L || any(!is.finite(vals))) {
    stop("weight bounds must be finite numeric scalars")
  }

  clamp_g <- function(x) {
    return(as.integer(max(1L, min(1000000L, round(as.double(x))))))
  }

  lo <- clamp_g(lower_grams)
  md <- max(lo, clamp_g(median_grams))
  hi <- max(md, clamp_g(upper_grams))

  if (!is.numeric(confidence) || length(confidence) != 1L || !is.finite(confidence)) {
    stop("confidence must be a finite numeric scalar")
  }

  return(
    weight_estimate_class(
      lower_grams = lo,
      median_grams = md,
      upper_grams = hi,
      confidence = max(0.0, min(1.0, as.double(confidence)))
    )
  )
}
