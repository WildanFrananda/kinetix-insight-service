unscored_reason_values <- c(
  UNSPECIFIED = 0L,
  MODEL_UNAVAILABLE = 1L,
  EMPTY_INPUT = 2L
)

unscored_reason_class <- S7::new_class(
  "unscored_reason",
  package = NULL,
  properties = list(
    name = S7::class_character,
    code = S7::class_integer
  ),
  validator = function(self) {
    if (length(self@name) != 1L || !(self@name %in% names(unscored_reason_values))) {
      return("name must be a valid unscored reason")
    }
    if (length(self@code) != 1L || is.na(self@code)) {
      return("code must be a non-NA integer scalar")
    }
    return(NULL)
  }
)

new_unscored_reason <- function(name) {
  if (!is.character(name) || length(name) != 1L || !(name %in% names(unscored_reason_values))) {
    stop(sprintf("invalid unscored reason: %s", as.character(name)))
  }

  return(
    unscored_reason_class(
      name = name,
      code = as.integer(unname(unscored_reason_values[[name]]))
    )
  )
}
