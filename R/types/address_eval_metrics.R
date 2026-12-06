new_address_eval_metrics <- function(
  sample_count,
  field_metrics,
  macro_f1,
  exact_match_share
) {
  if (!is.numeric(sample_count) || length(sample_count) != 1L || sample_count < 0) {
    stop("sample_count must be a non-negative numeric scalar")
  }

  if (!is.list(field_metrics)) {
    stop("field_metrics must be a named list")
  }

  if (!is.numeric(macro_f1) || length(macro_f1) != 1L || !is.finite(macro_f1)) {
    stop("macro_f1 must be a finite numeric scalar")
  }

  if (!is.numeric(exact_match_share) || length(exact_match_share) != 1L || !is.finite(exact_match_share)) {
    stop("exact_match_share must be a finite numeric scalar")
  }

  return(
    structure(
      list(
        sample_count = as.integer(sample_count),
        field_metrics = field_metrics,
        macro_f1 = as.double(macro_f1),
        exact_match_share = as.double(exact_match_share)
      ),
      class = "address_eval_metrics"
    )
  )
}
