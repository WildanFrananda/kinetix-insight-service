new_unavailable_demand_port <- function() {
  return(
    list(
      is_ready = function() {
        return(FALSE)
      },
      descriptor = function() {
        return(NULL)
      },
      forecast_demand = function(sku,
                                 category_slug,
                                 horizon_days,
                                 recent_daily_units,
                                 unit_price_idr,
                                 planned_discount_rate,
                                 start_date,
                                 is_flash_sale_planned) {
        stop("demand_forecast model slot is not loaded")
      }
    )
  )
}

new_demand_scoring_service <- function(
  live_model_port = new_unavailable_demand_port(),
  shadow_model_port = NULL
) {
  assert_demand_model_port(live_model_port)
  if (!is.null(shadow_model_port)) {
    assert_demand_model_port(shadow_model_port)
  }

  return(
    list(
      live_model_port = live_model_port,
      shadow_model_port = shadow_model_port
    )
  )
}

evaluate_demand_slot <- function(
  model_port,
  sku,
  category_slug,
  horizon_days,
  recent_daily_units,
  unit_price_idr,
  planned_discount_rate,
  start_date,
  is_flash_sale_planned
) {
  clean_sku <- trimws(as.character(sku))
  clean_date <- trimws(as.character(start_date))
  parsed_date <- suppressWarnings(as.Date(clean_date, format = "%Y-%m-%d"))
  hist_vec <- as.double(recent_daily_units)

  if (
    !nzchar(clean_sku) ||
      is.na(parsed_date) ||
      length(hist_vec) == 0L ||
      any(!is.finite(hist_vec))
  ) {
    return(
      new_demand_forecast_result(
        outcome = new_scoring_outcome("UNSCORED"),
        unscored_reason = new_unscored_reason("EMPTY_INPUT")
      )
    )
  }

  if (!isTRUE(model_port$is_ready())) {
    return(
      new_demand_forecast_result(
        outcome = new_scoring_outcome("UNSCORED"),
        unscored_reason = new_unscored_reason("MODEL_UNAVAILABLE")
      )
    )
  }

  clamped_h <- max(1L, min(30L, as.integer(horizon_days)))
  desc <- model_port$descriptor()
  pred <- model_port$forecast_demand(
    sku = clean_sku,
    category_slug = as.character(category_slug),
    horizon_days = clamped_h,
    recent_daily_units = pmax(0.0, hist_vec),
    unit_price_idr = max(0.0, as.double(unit_price_idr)),
    planned_discount_rate = max(0.0, min(1.0, as.double(planned_discount_rate))),
    start_date = clean_date,
    is_flash_sale_planned = isTRUE(is_flash_sale_planned)
  )

  return(
    new_demand_forecast_result(
      outcome = new_scoring_outcome("SCORED"),
      unscored_reason = new_unscored_reason("UNSPECIFIED"),
      model_id = desc@model_id,
      model_version = desc@model_version,
      forecasts = pred$points,
      confidence = pred$confidence
    )
  )
}

score_demand_forecast <- function(
  service,
  sku,
  category_slug = "",
  horizon_days = 7L,
  recent_daily_units = numeric(0),
  unit_price_idr = 0.0,
  planned_discount_rate = 0.0,
  start_date = "",
  is_flash_sale_planned = FALSE
) {
  return(
    evaluate_demand_slot(
      model_port = service$live_model_port,
      sku = sku,
      category_slug = category_slug,
      horizon_days = horizon_days,
      recent_daily_units = recent_daily_units,
      unit_price_idr = unit_price_idr,
      planned_discount_rate = planned_discount_rate,
      start_date = start_date,
      is_flash_sale_planned = is_flash_sale_planned
    )
  )
}

shadow_score_demand_forecast <- function(
  service,
  sku,
  category_slug = "",
  horizon_days = 7L,
  recent_daily_units = numeric(0),
  unit_price_idr = 0.0,
  planned_discount_rate = 0.0,
  start_date = "",
  is_flash_sale_planned = FALSE
) {
  if (is.null(service$shadow_model_port) || !isTRUE(service$shadow_model_port$is_ready())) {
    return(NULL)
  }

  return(
    evaluate_demand_slot(
      model_port = service$shadow_model_port,
      sku = sku,
      category_slug = category_slug,
      horizon_days = horizon_days,
      recent_daily_units = recent_daily_units,
      unit_price_idr = unit_price_idr,
      planned_discount_rate = planned_discount_rate,
      start_date = start_date,
      is_flash_sale_planned = is_flash_sale_planned
    )
  )
}
