assert_category_model_port <- function(port) {
  required_fns <- c("is_ready", "descriptor", "suggest_category")
  if (!is.list(port) && !is.environment(port)) {
    stop("category_model_port must be a list or environment")
  }

  for (fn_name in required_fns) {
    candidate <- port[[fn_name]]
    if (!is.function(candidate)) {
      stop(sprintf("category_model_port missing required function '%s'", fn_name))
    }
  }

  return(invisible(port))
}
