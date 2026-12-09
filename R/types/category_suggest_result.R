new_category_suggest_result <- function(
  outcome,
  unscored_reason = new_unscored_reason("UNSPECIFIED"),
  model_id = "",
  model_version = "",
  suggestions = list()
) {
  if (!inherits(outcome, "scoring_outcome")) {
    stop("outcome must be a scoring_outcome")
  }

  if (!inherits(unscored_reason, "unscored_reason")) {
    stop("unscored_reason must be an unscored_reason")
  }

  if (!is.list(suggestions)) {
    stop("suggestions must be a list of category_suggestion")
  }

  for (cand in suggestions) {
    if (!inherits(cand, "category_suggestion")) {
      stop("every suggestion element must be a category_suggestion")
    }
  }

  return(
    structure(
      list(
        outcome = outcome,
        unscored_reason = unscored_reason,
        model_id = as.character(model_id),
        model_version = as.character(model_version),
        suggestions = suggestions
      ),
      class = "category_suggest_result"
    )
  )
}
