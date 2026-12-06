new_address_parse_result <- function(
  outcome,
  unscored_reason,
  model_id = "",
  model_version = "",
  parsed = NULL,
  confidence = 0.0
) {
  if (!inherits(outcome, "scoring_outcome")) {
    stop("outcome must be a scoring_outcome")
  }

  if (!inherits(unscored_reason, "unscored_reason")) {
    stop("unscored_reason must be an unscored_reason")
  }

  if (!is.character(model_id) || length(model_id) != 1L || is.na(model_id)) {
    stop("model_id must be a non-NA scalar string")
  }

  if (!is.character(model_version) || length(model_version) != 1L || is.na(model_version)) {
    stop("model_version must be a non-NA scalar string")
  }

  if (!is.null(parsed) && !inherits(parsed, "parsed_address")) {
    stop("parsed must be NULL or a parsed_address")
  }

  if (!is.numeric(confidence) || length(confidence) != 1L || !is.finite(confidence)) {
    stop("confidence must be a finite numeric scalar")
  }

  return(
    structure(
      list(
        outcome = outcome,
        unscored_reason = unscored_reason,
        model_id = model_id,
        model_version = model_version,
        parsed = parsed,
        confidence = as.double(confidence)
      ),
      class = "address_parse_result"
    )
  )
}
