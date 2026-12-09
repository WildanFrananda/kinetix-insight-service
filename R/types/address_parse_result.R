address_parse_result_class <- S7::new_class(
  "address_parse_result",
  package = NULL,
  properties = list(
    outcome = S7::class_any,
    unscored_reason = S7::class_any,
    model_id = S7::class_character,
    model_version = S7::class_character,
    parsed = S7::class_any,
    confidence = S7::class_double
  ),
  validator = function(self) {
    if (!inherits(self@outcome, "scoring_outcome")) {
      return("outcome must be a scoring_outcome")
    }
    if (!inherits(self@unscored_reason, "unscored_reason")) {
      return("unscored_reason must be an unscored_reason")
    }
    if (length(self@model_id) != 1L || is.na(self@model_id)) {
      return("model_id must be a non-NA scalar string")
    }
    if (length(self@model_version) != 1L || is.na(self@model_version)) {
      return("model_version must be a non-NA scalar string")
    }
    if (!is.null(self@parsed) && !inherits(self@parsed, "parsed_address")) {
      return("parsed must be NULL or a parsed_address")
    }
    if (length(self@confidence) != 1L || !is.finite(self@confidence)) {
      return("confidence must be a finite numeric scalar")
    }
    return(NULL)
  }
)

new_address_parse_result <- function(
  outcome,
  unscored_reason,
  model_id = "",
  model_version = "",
  parsed = NULL,
  confidence = 0.0
) {
  return(
    address_parse_result_class(
      outcome = outcome,
      unscored_reason = unscored_reason,
      model_id = model_id,
      model_version = model_version,
      parsed = parsed,
      confidence = as.double(confidence)
    )
  )
}
