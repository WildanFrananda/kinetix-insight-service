emotion_classify_result_class <- S7::new_class(
  "emotion_classify_result",
  package = NULL,
  properties = list(
    outcome = S7::class_any,
    unscored_reason = S7::class_any,
    model_id = S7::class_character,
    model_version = S7::class_character,
    top_emotion = S7::class_character,
    sentiment = S7::class_character,
    confidence = S7::class_double,
    scores = S7::class_list
  ),
  validator = function(self) {
    if (!inherits(self@outcome, "scoring_outcome")) {
      return("outcome must be a scoring_outcome")
    }
    if (!inherits(self@unscored_reason, "unscored_reason")) {
      return("unscored_reason must be an unscored_reason")
    }
    if (length(self@confidence) != 1L || !is.finite(self@confidence)) {
      return("confidence must be a finite numeric scalar")
    }
    for (sc in self@scores) {
      if (!inherits(sc, "emotion_score")) {
        return("every score element must be an emotion_score")
      }
    }
    return(NULL)
  }
)

new_emotion_classify_result <- function(
  outcome,
  unscored_reason = new_unscored_reason("UNSPECIFIED"),
  model_id = "",
  model_version = "",
  top_emotion = "",
  sentiment = "",
  confidence = 0.0,
  scores = list()
) {
  if (!is.numeric(confidence) || length(confidence) != 1L || !is.finite(confidence)) {
    stop("confidence must be a finite numeric scalar")
  }

  return(
    emotion_classify_result_class(
      outcome = outcome,
      unscored_reason = unscored_reason,
      model_id = as.character(model_id),
      model_version = as.character(model_version),
      top_emotion = as.character(top_emotion),
      sentiment = as.character(sentiment),
      confidence = max(0.0, min(1.0, as.double(confidence))),
      scores = scores
    )
  )
}
