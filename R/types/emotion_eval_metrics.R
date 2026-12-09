emotion_eval_metrics_class <- S7::new_class(
  "emotion_eval_metrics",
  package = NULL,
  properties = list(
    sample_count = S7::class_integer,
    accuracy = S7::class_double,
    macro_f1 = S7::class_double,
    per_emotion = S7::class_list
  ),
  validator = function(self) {
    if (length(self@sample_count) != 1L || is.na(self@sample_count) || self@sample_count < 0L) {
      return("sample_count must be a non-negative integer scalar")
    }
    if (length(self@accuracy) != 1L || !is.finite(self@accuracy)) {
      return("accuracy must be a finite numeric scalar")
    }
    if (length(self@macro_f1) != 1L || !is.finite(self@macro_f1)) {
      return("macro_f1 must be a finite numeric scalar")
    }
    return(NULL)
  }
)

new_emotion_eval_metrics <- function(sample_count, accuracy, macro_f1, per_emotion) {
  if (!is.numeric(sample_count) || length(sample_count) != 1L || sample_count < 0) {
    stop("sample_count must be a non-negative numeric scalar")
  }

  return(
    emotion_eval_metrics_class(
      sample_count = as.integer(sample_count),
      accuracy = as.double(accuracy),
      macro_f1 = as.double(macro_f1),
      per_emotion = per_emotion
    )
  )
}
