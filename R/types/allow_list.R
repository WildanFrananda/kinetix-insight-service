new_allow_list <- function(scopes, errors = character(0)) {
  if (!is.list(scopes)) {
    stop("scopes must be a named list")
  }

  if (!is.character(errors)) {
    stop("errors must be a character vector")
  }

  return(
    structure(
      list(
        ok = length(errors) == 0L,
        scopes = scopes,
        errors = errors
      ),
      class = "allow_list"
    )
  )
}
