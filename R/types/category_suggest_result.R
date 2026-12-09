category_suggest_result_class <- S7::new_class(
  "category_suggest_result",
  package = NULL,
  properties = list(
    outcome = S7::class_any,
    unscored_reason = S7::class_any,
    model_id = S7::class_character,
    model_version = S7::class_character,
    suggestions = S7::class_list
  ),
  validator = function(self) {
    if (!inherits(self@outcome, "scoring_outcome")) {
      return("outcome must be a scoring_outcome")
    }
    if (!inherits(self@unscored_reason, "unscored_reason")) {
      return("unscored_reason must be an unscored_reason")
    }
    for (cand in self@suggestions) {
      if (!inherits(cand, "category_suggestion")) {
        return("every suggestion element must be a category_suggestion")
      }
    }
    return(NULL)
  }
)

new_category_suggest_result <- function(
  outcome,
  unscored_reason = new_unscored_reason("UNSPECIFIED"),
  model_id = "",
  model_version = "",
  suggestions = list()
) {
  return(
    category_suggest_result_class(
      outcome = outcome,
      unscored_reason = unscored_reason,
      model_id = as.character(model_id),
      model_version = as.character(model_version),
      suggestions = suggestions
    )
  )
}
