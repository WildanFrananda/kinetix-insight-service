allow_list_class <- S7::new_class(
  "allow_list",
  package = NULL,
  properties = list(
    ok = S7::class_logical,
    scopes = S7::class_list,
    errors = S7::class_character
  ),
  validator = function(self) {
    if (length(self@ok) != 1L || is.na(self@ok)) {
      return("ok must be a non-NA logical scalar")
    }
    return(NULL)
  }
)

new_allow_list <- function(scopes, errors = character(0)) {
  if (!is.list(scopes)) {
    stop("scopes must be a named list")
  }

  if (!is.character(errors)) {
    stop("errors must be a character vector")
  }

  return(
    allow_list_class(
      ok = length(errors) == 0L,
      scopes = scopes,
      errors = errors
    )
  )
}
