load_demand_model_slot <- function(model_dir, alias_name = "live") {
  bad_rds <- scan_forbidden_rds_files(model_dir)
  if (length(bad_rds) > 0L) {
    stop("forbidden .rds artefact detected in model directory", call. = FALSE)
  }

  slot_dir <- file.path(model_dir, "demand_forecast", alias_name)
  manifest_path <- file.path(slot_dir, "manifest.json")
  if (!file.exists(manifest_path)) {
    return(new_unavailable_demand_port())
  }

  manifest <- jsonlite::fromJSON(manifest_path, simplifyVector = TRUE)
  if (!grepl("^[0-9a-f]{40}$", as.character(manifest$commit_sha))) {
    stop(sprintf("manifest %s must carry a 40-char hex commit_sha", manifest_path), call. = FALSE)
  }

  desc <- new_model_descriptor(
    model_id = as.character(manifest$model_id),
    model_version = as.character(manifest$model_version),
    format = as.character(manifest$format),
    commit_sha = as.character(manifest$commit_sha)
  )

  if (!identical(desc@format, "lightgbm_text")) {
    stop(sprintf("unsupported demand_forecast model format: %s", desc@format), call. = FALSE)
  }

  q10_path <- file.path(slot_dir, as.character(manifest$model_files$q10))
  q50_path <- file.path(slot_dir, as.character(manifest$model_files$q50))
  q90_path <- file.path(slot_dir, as.character(manifest$model_files$q90))
  for (p in c(q10_path, q50_path, q90_path)) {
    if (!file.exists(p) || grepl("\\.rds$", p, ignore.case = TRUE)) {
      stop(sprintf("invalid or missing LightGBM demand model file: %s", p), call. = FALSE)
    }
  }

  m_q10 <- lightgbm::lgb.load(q10_path)
  m_q50 <- lightgbm::lgb.load(q50_path)
  m_q90 <- lightgbm::lgb.load(q90_path)

  return(
    list(
      is_ready = function() {
        return(TRUE)
      },
      descriptor = function() {
        return(desc)
      },
      forecast_demand = function(sku,
                                 category_slug,
                                 horizon_days,
                                 recent_daily_units,
                                 unit_price_idr,
                                 planned_discount_rate,
                                 start_date,
                                 is_flash_sale_planned) {
        rolling_hist <- as.double(recent_daily_units)
        anchor_start <- as.Date(start_date, format = "%Y-%m-%d")
        points <- vector("list", horizon_days)
        rel_spreads <- numeric(horizon_days)

        for (step in seq_len(horizon_days)) {
          f_date <- format(anchor_start + (step - 1L), "%Y-%m-%d")
          x_row <- build_demand_feature_row(
            history_units = rolling_hist,
            forecast_date = f_date,
            category_slug = category_slug,
            unit_price_idr = unit_price_idr,
            discount_rate = planned_discount_rate,
            is_flash_sale = is_flash_sale_planned,
            horizon_day = step
          )

          p10 <- max(0.0, expm1(as.double(stats::predict(m_q10, x_row))[[1L]]))
          p50 <- max(p10, expm1(as.double(stats::predict(m_q50, x_row))[[1L]]))
          p90 <- max(p50, expm1(as.double(stats::predict(m_q90, x_row))[[1L]]))

          points[[step]] <- new_demand_forecast_point(
            day_offset = step,
            forecast_date = f_date,
            lower_units = p10,
            median_units = p50,
            upper_units = p90
          )
          rel_spreads[[step]] <- log1p(p90) - log1p(p10)
          rolling_hist <- c(rolling_hist, p50)
        }

        conf <- 1.0 / (1.0 + mean(rel_spreads))
        return(
          list(
            points = points,
            confidence = max(0.0, min(1.0, conf))
          )
        )
      }
    )
  )
}
