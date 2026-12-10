new_unavailable_emotion_port <- function() {
  return(
    list(
      is_ready = function() {
        return(FALSE)
      },
      descriptor = function() {
        return(NULL)
      },
      classify_emotion = function(review_text) {
        stop("review_emotion model slot is not loaded")
      }
    )
  )
}

new_emotion_scoring_service <- function(
  live_model_port = new_unavailable_emotion_port(),
  shadow_model_port = NULL
) {
  assert_emotion_model_port(live_model_port)
  if (!is.null(shadow_model_port)) {
    assert_emotion_model_port(shadow_model_port)
  }

  return(
    list(
      live_model_port = live_model_port,
      shadow_model_port = shadow_model_port
    )
  )
}

evaluate_emotion_slot <- function(model_port, review_text) {
  clean_text <- normalize_review_text(review_text)
  if (!nzchar(clean_text)) {
    return(
      new_emotion_classify_result(
        outcome = new_scoring_outcome("UNSCORED"),
        unscored_reason = new_unscored_reason("EMPTY_INPUT")
      )
    )
  }

  if (!isTRUE(model_port$is_ready())) {
    return(
      new_emotion_classify_result(
        outcome = new_scoring_outcome("UNSCORED"),
        unscored_reason = new_unscored_reason("MODEL_UNAVAILABLE")
      )
    )
  }

  desc <- model_port$descriptor()
  probs <- model_port$classify_emotion(review_text)
  classes <- names(probs)
  if (is.null(classes) || length(classes) == 0L) {
    classes <- review_emotion_labels()
  }

  ord <- order(as.double(probs), decreasing = TRUE)
  score_items <- vector("list", length(ord))
  for (i in seq_along(ord)) {
    idx <- ord[[i]]
    score_items[[i]] <- new_emotion_score(
      emotion = classes[[idx]],
      probability = as.double(probs[[idx]])
    )
  }

  top_item <- score_items[[1L]]
  return(
    new_emotion_classify_result(
      outcome = new_scoring_outcome("SCORED"),
      unscored_reason = new_unscored_reason("UNSPECIFIED"),
      model_id = desc@model_id,
      model_version = desc@model_version,
      top_emotion = top_item@emotion,
      sentiment = emotion_to_sentiment(top_item@emotion),
      confidence = top_item@probability,
      scores = score_items
    )
  )
}

score_review_emotion <- function(service, review_text) {
  return(evaluate_emotion_slot(service$live_model_port, review_text))
}

shadow_score_emotion <- function(service, review_text) {
  if (is.null(service$shadow_model_port) || !isTRUE(service$shadow_model_port$is_ready())) {
    return(NULL)
  }

  return(evaluate_emotion_slot(service$shadow_model_port, review_text))
}
