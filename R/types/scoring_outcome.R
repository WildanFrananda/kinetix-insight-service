scoring_outcome_values <- c(
  UNSPECIFIED = 0L,
  SCORED = 1L,
  UNSCORED = 2L
)

scoring_outcome_class <- S7::new_class(
  "scoring_outcome",
  package = NULL,
  properties = list(
    name = S7::class_character,
    code = S7::class_integer
  ),
  validator = function(self) {
    if (length(self@name) != 1L || !(self@name %in% names(scoring_outcome_values))) {
      return("name must be a valid scoring outcome")
    }
    if (length(self@code) != 1L || is.na(self@code)) {
      return("code must be a non-NA integer scalar")
    }
    return(NULL)
  }
)

new_scoring_outcome <- function(name) {
  if (!is.character(name) || length(name) != 1L || !(name %in% names(scoring_outcome_values))) {
    stop(sprintf("invalid scoring outcome: %s", as.character(name)))
  }

  return(
    scoring_outcome_class(
      name = name,
      code = as.integer(unname(scoring_outcome_values[[name]]))
    )
  )
}
