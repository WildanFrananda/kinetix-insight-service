emotion_score_class <- S7::new_class(
  "emotion_score",
  package = NULL,
  properties = list(
    emotion = S7::class_character,
    probability = S7::class_double
  ),
  validator = function(self) {
    if (length(self@emotion) != 1L || is.na(self@emotion) || !nzchar(self@emotion)) {
      return("emotion must be a non-empty scalar string")
    }
    if (length(self@probability) != 1L || !is.finite(self@probability)) {
      return("probability must be a finite numeric scalar")
    }
    return(NULL)
  }
)

new_emotion_score <- function(emotion, probability) {
  if (!is.numeric(probability) || length(probability) != 1L || !is.finite(probability)) {
    stop("probability must be a finite numeric scalar")
  }

  return(
    emotion_score_class(
      emotion = tolower(trimws(as.character(emotion))),
      probability = max(0.0, min(1.0, as.double(probability)))
    )
  )
}
