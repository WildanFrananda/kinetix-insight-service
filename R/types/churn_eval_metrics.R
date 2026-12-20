churn_eval_metrics_class <- S7::new_class(
  "churn_eval_metrics",
  package = NULL,
  properties = list(
    sample_count = S7::class_integer,
    positive_rate = S7::class_double,
    roc_auc = S7::class_double,
    pr_auc = S7::class_double,
    brier_score = S7::class_double,
    c_index = S7::class_double
  ),
  validator = function(self) {
    if (length(self@sample_count) != 1L || is.na(self@sample_count) || self@sample_count < 1L) {
      return("sample_count must be a positive integer scalar")
    }
    scalars <- c(
      self@positive_rate,
      self@roc_auc,
      self@pr_auc,
      self@brier_score,
      self@c_index
    )
    if (length(scalars) != 5L || any(!is.finite(scalars))) {
      return("churn metrics must be finite numeric scalars")
    }
    return(NULL)
  }
)

new_churn_eval_metrics <- function(
  sample_count,
  positive_rate,
  roc_auc,
  pr_auc,
  brier_score,
  c_index
) {
  return(
    churn_eval_metrics_class(
      sample_count = as.integer(sample_count),
      positive_rate = as.double(positive_rate),
      roc_auc = as.double(roc_auc),
      pr_auc = as.double(pr_auc),
      brier_score = as.double(brier_score),
      c_index = as.double(c_index)
    )
  )
}
