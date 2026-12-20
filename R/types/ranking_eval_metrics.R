ranking_eval_metrics_class <- S7::new_class(
  "ranking_eval_metrics",
  package = NULL,
  properties = list(
    sample_count = S7::class_integer,
    k = S7::class_integer,
    recall_at_k = S7::class_double,
    ndcg_at_k = S7::class_double,
    hit_rate_at_k = S7::class_double
  ),
  validator = function(self) {
    if (length(self@sample_count) != 1L || is.na(self@sample_count) || self@sample_count < 1L) {
      return("sample_count must be a positive integer scalar")
    }
    if (length(self@k) != 1L || is.na(self@k) || self@k < 1L) {
      return("k must be a positive integer scalar")
    }
    scalars <- c(self@recall_at_k, self@ndcg_at_k, self@hit_rate_at_k)
    if (length(scalars) != 3L || any(!is.finite(scalars))) {
      return("ranking metrics must be finite numeric scalars")
    }
    return(NULL)
  }
)

new_ranking_eval_metrics <- function(
  sample_count,
  k,
  recall_at_k,
  ndcg_at_k,
  hit_rate_at_k
) {
  return(
    ranking_eval_metrics_class(
      sample_count = as.integer(sample_count),
      k = as.integer(k),
      recall_at_k = as.double(recall_at_k),
      ndcg_at_k = as.double(ndcg_at_k),
      hit_rate_at_k = as.double(hit_rate_at_k)
    )
  )
}
