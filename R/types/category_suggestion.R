category_suggestion_class <- S7::new_class(
  "category_suggestion",
  package = NULL,
  properties = list(
    category_slug = S7::class_character,
    category_name = S7::class_character,
    score = S7::class_double
  ),
  validator = function(self) {
    if (length(self@category_slug) != 1L || is.na(self@category_slug) || !nzchar(self@category_slug)) {
      return("category_slug must be a non-empty character scalar")
    }
    if (length(self@category_name) != 1L || is.na(self@category_name) || !nzchar(self@category_name)) {
      return("category_name must be a non-empty character scalar")
    }
    if (length(self@score) != 1L || !is.finite(self@score)) {
      return("score must be a finite numeric scalar")
    }
    return(NULL)
  }
)

new_category_suggestion <- function(category_slug, category_name, score) {
  if (!is.numeric(score) || length(score) != 1L || !is.finite(score)) {
    stop("score must be a finite numeric scalar")
  }

  return(
    category_suggestion_class(
      category_slug = as.character(category_slug),
      category_name = as.character(category_name),
      score = max(0.0, min(1.0, as.double(score)))
    )
  )
}
