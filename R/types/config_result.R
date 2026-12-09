config_result_class <- S7::new_class(
  "config_result",
  package = NULL,
  properties = list(
    ok = S7::class_logical,
    config = S7::class_any,
    errors = S7::class_character
  ),
  validator = function(self) {
    if (length(self@ok) != 1L || is.na(self@ok)) {
      return("ok must be a non-NA logical scalar")
    }
    if (!is.null(self@config) && !inherits(self@config, "service_config")) {
      return("config must be NULL or a service_config")
    }
    return(NULL)
  }
)

new_config_result <- function(ok, config = NULL, errors = character(0)) {
  return(
    config_result_class(
      ok = ok,
      config = config,
      errors = errors
    )
  )
}
