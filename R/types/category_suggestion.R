new_category_suggestion <- function(category_slug, category_name, score) {
  if (!is.character(category_slug) || length(category_slug) != 1L || !nzchar(category_slug)) {
    stop("category_slug must be a non-empty character scalar")
  }

  if (!is.character(category_name) || length(category_name) != 1L || !nzchar(category_name)) {
    stop("category_name must be a non-empty character scalar")
  }

  if (!is.numeric(score) || length(score) != 1L || !is.finite(score)) {
    stop("score must be a finite numeric scalar")
  }

  return(
    structure(
      list(
        category_slug = as.character(category_slug),
        category_name = as.character(category_name),
        score = max(0.0, min(1.0, as.double(score)))
      ),
      class = "category_suggestion"
    )
  )
}
