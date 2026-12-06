new_config_result <- function(ok, config = NULL, errors = character(0)) {
  if (!is.logical(ok) || length(ok) != 1L || is.na(ok)) {
    stop("ok must be a non-NA logical scalar")
  }

  if (!is.character(errors)) {
    stop("errors must be a character vector")
  }

  return(
    structure(
      list(
        ok = ok,
        config = config,
        errors = errors
      ),
      class = "config_result"
    )
  )
}
