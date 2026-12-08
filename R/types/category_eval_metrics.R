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

  scalars <- c(accuracy_top1, accuracy_top3, macro_f1)
  if (!is.numeric(scalars) || any(!is.finite(scalars))) {
    stop("accuracy and macro_f1 values must be finite numeric scalars")
  }

  if (!is.list(per_class)) {
    stop("per_class must be a named list")
  }

  return(
    structure(
      list(
        sample_count = as.integer(sample_count),
        accuracy_top1 = as.double(accuracy_top1),
        accuracy_top3 = as.double(accuracy_top3),
        macro_f1 = as.double(macro_f1),
        per_class = per_class
      ),
      class = "category_eval_metrics"
    )
  )
}
