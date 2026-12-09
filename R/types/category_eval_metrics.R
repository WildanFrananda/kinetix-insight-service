category_eval_metrics_class <- S7::new_class(
  "category_eval_metrics",
  package = NULL,
  properties = list(
    sample_count = S7::class_integer,
    accuracy_top1 = S7::class_double,
    accuracy_top3 = S7::class_double,
    macro_f1 = S7::class_double,
    per_class = S7::class_list
  ),
  validator = function(self) {
    if (length(self@sample_count) != 1L || is.na(self@sample_count) || self@sample_count < 0L) {
      return("sample_count must be a non-negative integer scalar")
    }
    scalars <- c(self@accuracy_top1, self@accuracy_top3, self@macro_f1)
    if (length(scalars) != 3L || any(!is.finite(scalars))) {
      return("accuracy and macro_f1 values must be finite numeric scalars")
    }
    return(NULL)
  }
)

new_category_eval_metrics <- function(
  sample_count,
  accuracy_top1,
  accuracy_top3,
  macro_f1,
  per_class
) {
  if (!is.numeric(sample_count) || length(sample_count) != 1L || sample_count < 0) {
    stop("sample_count must be a non-negative numeric scalar")
  }

  return(
    category_eval_metrics_class(
      sample_count = as.integer(sample_count),
      accuracy_top1 = as.double(accuracy_top1),
      accuracy_top3 = as.double(accuracy_top3),
      macro_f1 = as.double(macro_f1),
      per_class = per_class
    )
  )
}
