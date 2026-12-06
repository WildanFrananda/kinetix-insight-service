scoring_outcome_values <- c(
  UNSPECIFIED = 0L,
  SCORED = 1L,
  UNSCORED = 2L
)

new_scoring_outcome <- function(name) {
  if (!is.character(name) || length(name) != 1L || !(name %in% names(scoring_outcome_values))) {
    stop(sprintf("invalid scoring outcome: %s", as.character(name)))
  }

  return(
    structure(
      list(
        name = name,
        code = unname(scoring_outcome_values[[name]])
      ),
      class = "scoring_outcome"
    )
  )
}
