address_eval_metrics_class <- S7::new_class(
  "address_eval_metrics",
  package = NULL,
  properties = list(
    sample_count = S7::class_integer,
    field_metrics = S7::class_list,
    macro_f1 = S7::class_double,
    exact_match_share = S7::class_double
  ),
  validator = function(self) {
    if (length(self@sample_count) != 1L || is.na(self@sample_count) || self@sample_count < 0L) {
      return("sample_count must be a non-negative integer scalar")
    }
    if (length(self@macro_f1) != 1L || !is.finite(self@macro_f1)) {
      return("macro_f1 must be a finite numeric scalar")
    }
    if (length(self@exact_match_share) != 1L || !is.finite(self@exact_match_share)) {
      return("exact_match_share must be a finite numeric scalar")
    }
    return(NULL)
  }
)

new_address_eval_metrics <- function(
  sample_count,
  field_metrics,
  macro_f1,
  exact_match_share
) {
  if (!is.numeric(sample_count) || length(sample_count) != 1L || sample_count < 0) {
    stop("sample_count must be a non-negative numeric scalar")
  }

  return(
    address_eval_metrics_class(
      sample_count = as.integer(sample_count),
      field_metrics = field_metrics,
      macro_f1 = as.double(macro_f1),
      exact_match_share = as.double(exact_match_share)
    )
  )
}
