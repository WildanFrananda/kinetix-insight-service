new_unavailable_weight_port <- function() {
  return(
    list(
      is_ready = function() {
        return(FALSE)
      },
      descriptor = function() {
        return(NULL)
      },
      estimate_weight = function(title, description, category_slug, length_mm, width_mm, height_mm) {
        stop("shipping_weight model slot is not loaded")
      }
    )
  )
}

new_unavailable_category_port <- function() {
  return(
    list(
      is_ready = function() {
        return(FALSE)
      },
      descriptor = function() {
        return(NULL)
      },
      suggest_category = function(title, description, length_mm, width_mm, height_mm, top_k) {
        stop("category_suggest model slot is not loaded")
      }
    )
  )
}

new_product_scoring_service <- function(
  weight_live_port = new_unavailable_weight_port(),
  weight_shadow_port = NULL,
  cat_live_port = new_unavailable_category_port(),
  cat_shadow_port = NULL
) {
  assert_weight_model_port(weight_live_port)
  if (!is.null(weight_shadow_port)) {
    assert_weight_model_port(weight_shadow_port)
  }

  assert_category_model_port(cat_live_port)
  if (!is.null(cat_shadow_port)) {
    assert_category_model_port(cat_shadow_port)
  }

  return(
    list(
      weight_live_port = weight_live_port,
      weight_shadow_port = weight_shadow_port,
      cat_live_port = cat_live_port,
      cat_shadow_port = cat_shadow_port
    )
  )
}

evaluate_weight_slot <- function(
  model_port,
  title,
  description,
  category_slug,
  length_mm,
  width_mm,
  height_mm
) {
  clean_title <- normalize_product_text(title)
  clean_desc <- normalize_product_text(description)
  if (!nzchar(clean_title) && !nzchar(clean_desc)) {
    return(
      new_weight_estimate_result(
        outcome = new_scoring_outcome("UNSCORED"),
        unscored_reason = new_unscored_reason("EMPTY_INPUT")
      )
    )
  }

  if (!isTRUE(model_port$is_ready())) {
    return(
      new_weight_estimate_result(
        outcome = new_scoring_outcome("UNSCORED"),
        unscored_reason = new_unscored_reason("MODEL_UNAVAILABLE")
      )
    )
  }

  desc <- model_port$descriptor()
  est <- model_port$estimate_weight(
    title = title,
    description = description,
    category_slug = category_slug,
    length_mm = length_mm,
    width_mm = width_mm,
    height_mm = height_mm
  )

  return(
    new_weight_estimate_result(
      outcome = new_scoring_outcome("SCORED"),
      unscored_reason = new_unscored_reason("UNSPECIFIED"),
      model_id = desc@model_id,
      model_version = desc@model_version,
      estimate = est,
      confidence = est@confidence
    )
  )
}

score_shipping_weight <- function(
  service,
  title,
  description = "",
  category_slug = "",
  length_mm = 0L,
  width_mm = 0L,
  height_mm = 0L
) {
  return(
    evaluate_weight_slot(
      service$weight_live_port,
      title = title,
      description = description,
      category_slug = category_slug,
      length_mm = length_mm,
      width_mm = width_mm,
      height_mm = height_mm
    )
  )
}

shadow_score_weight <- function(
  service,
  title,
  description = "",
  category_slug = "",
  length_mm = 0L,
  width_mm = 0L,
  height_mm = 0L
) {
  if (is.null(service$weight_shadow_port) || !isTRUE(service$weight_shadow_port$is_ready())) {
    return(NULL)
  }

  return(
    evaluate_weight_slot(
      service$weight_shadow_port,
      title = title,
      description = description,
      category_slug = category_slug,
      length_mm = length_mm,
      width_mm = width_mm,
      height_mm = height_mm
    )
  )
}

evaluate_category_slot <- function(
  model_port,
  title,
  description,
  length_mm,
  width_mm,
  height_mm,
  top_k = 3L
) {
  clean_title <- normalize_product_text(title)
  clean_desc <- normalize_product_text(description)
  if (!nzchar(clean_title) && !nzchar(clean_desc)) {
    return(
      new_category_suggest_result(
        outcome = new_scoring_outcome("UNSCORED"),
        unscored_reason = new_unscored_reason("EMPTY_INPUT")
      )
    )
  }

  if (!isTRUE(model_port$is_ready())) {
    return(
      new_category_suggest_result(
        outcome = new_scoring_outcome("UNSCORED"),
        unscored_reason = new_unscored_reason("MODEL_UNAVAILABLE")
      )
    )
  }

  raw_k <- suppressWarnings(as.integer(top_k))
  eff_k <- if (is.na(raw_k) || raw_k <= 0L) 3L else min(12L, raw_k)
  desc <- model_port$descriptor()
  cands <- model_port$suggest_category(
    title = title,
    description = description,
    length_mm = length_mm,
    width_mm = width_mm,
    height_mm = height_mm,
    top_k = eff_k
  )

  return(
    new_category_suggest_result(
      outcome = new_scoring_outcome("SCORED"),
      unscored_reason = new_unscored_reason("UNSPECIFIED"),
      model_id = desc@model_id,
      model_version = desc@model_version,
      suggestions = cands
    )
  )
}

score_category_suggest <- function(
  service,
  title,
  description = "",
  length_mm = 0L,
  width_mm = 0L,
  height_mm = 0L,
  top_k = 3L
) {
  return(
    evaluate_category_slot(
      service$cat_live_port,
      title = title,
      description = description,
      length_mm = length_mm,
      width_mm = width_mm,
      height_mm = height_mm,
      top_k = top_k
    )
  )
}

shadow_score_category <- function(
  service,
  title,
  description = "",
  length_mm = 0L,
  width_mm = 0L,
  height_mm = 0L,
  top_k = 3L
) {
  if (is.null(service$cat_shadow_port) || !isTRUE(service$cat_shadow_port$is_ready())) {
    return(NULL)
  }

  return(
    evaluate_category_slot(
      service$cat_shadow_port,
      title = title,
      description = description,
      length_mm = length_mm,
      width_mm = width_mm,
      height_mm = height_mm,
      top_k = top_k
    )
  )
}
