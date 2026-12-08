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
    structure(
      list(
        lower_grams = lo,
        median_grams = md,
        upper_grams = hi,
        confidence = max(0.0, min(1.0, as.double(confidence)))
      ),
      class = "weight_estimate"
    )
  )
}
