unscored_reason_values <- c(
  UNSPECIFIED = 0L,
  MODEL_UNAVAILABLE = 1L,
  EMPTY_INPUT = 2L
)

new_unscored_reason <- function(name) {
  if (!is.character(name) || length(name) != 1L || !(name %in% names(unscored_reason_values))) {
    stop(sprintf("invalid unscored reason: %s", as.character(name)))
  }

  return(
    structure(
      list(
        name = name,
        code = unname(unscored_reason_values[[name]])
      ),
      class = "unscored_reason"
    )
  )
}
