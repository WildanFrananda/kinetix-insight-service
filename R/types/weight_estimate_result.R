new_weight_estimate_result <- function(
  outcome,
  unscored_reason = new_unscored_reason("UNSPECIFIED"),
  model_id = "",
  model_version = "",
  estimate = NULL,
  confidence = 0.0
) {
  if (!inherits(outcome, "scoring_outcome")) {
    stop("outcome must be a scoring_outcome")
  }

  if (!inherits(unscored_reason, "unscored_reason")) {
    stop("unscored_reason must be an unscored_reason")
  }

  if (!is.null(estimate) && !inherits(estimate, "weight_estimate")) {
    stop("estimate must be NULL or a weight_estimate")
  }

  if (!is.numeric(confidence) || length(confidence) != 1L || !is.finite(confidence)) {
    stop("confidence must be a finite numeric scalar")
  }

  return(
    structure(
      list(
        outcome = outcome,
        unscored_reason = unscored_reason,
        model_id = as.character(model_id),
        model_version = as.character(model_version),
        estimate = estimate,
        confidence = max(0.0, min(1.0, as.double(confidence)))
      ),
      class = "weight_estimate_result"
    )
  )
}
