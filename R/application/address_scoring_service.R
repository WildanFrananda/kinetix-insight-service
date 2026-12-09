new_address_scoring_service <- function(live_model_port, shadow_model_port = NULL) {
  assert_address_model_port(live_model_port)
  if (!is.null(shadow_model_port)) {
    assert_address_model_port(shadow_model_port)
  }

  return(
    list(
      live_model_port = live_model_port,
      shadow_model_port = shadow_model_port
    )
  )
}

evaluate_address_slot <- function(model_port, raw_address) {
  tokens <- tokenize_address(raw_address)
  if (length(tokens) == 0L) {
    return(
      new_address_parse_result(
        outcome = new_scoring_outcome("UNSCORED"),
        unscored_reason = new_unscored_reason("EMPTY_INPUT")
      )
    )
  }

  if (!isTRUE(model_port$is_ready())) {
    return(
      new_address_parse_result(
        outcome = new_scoring_outcome("UNSCORED"),
        unscored_reason = new_unscored_reason("MODEL_UNAVAILABLE")
      )
    )
  }

  desc <- model_port$descriptor()
  prediction <- model_port$parse_tokens(tokens)

  return(
    new_address_parse_result(
      outcome = new_scoring_outcome("SCORED"),
      unscored_reason = new_unscored_reason("UNSPECIFIED"),
      model_id = desc@model_id,
      model_version = desc@model_version,
      parsed = prediction$parsed,
      confidence = prediction$confidence
    )
  )
}

score_address <- function(service, raw_address) {
  return(evaluate_address_slot(service$live_model_port, raw_address))
}

shadow_score_address <- function(service, raw_address) {
  if (is.null(service$shadow_model_port) || !isTRUE(service$shadow_model_port$is_ready())) {
    return(NULL)
  }

  return(evaluate_address_slot(service$shadow_model_port, raw_address))
}
