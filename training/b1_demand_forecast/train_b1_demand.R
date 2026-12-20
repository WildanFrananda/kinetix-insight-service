source("R/bootstrap.R", local = FALSE, encoding = "UTF-8")
load_service_sources(".")

read_demand_input <- function(input_path) {
  if (grepl("\\.parquet$", input_path, ignore.case = TRUE)) {
    if (requireNamespace("arrow", quietly = TRUE)) {
      return(as.data.frame(arrow::read_parquet(input_path)))
    }
    if (requireNamespace("nanoparquet", quietly = TRUE)) {
      return(as.data.frame(nanoparquet::read_parquet(input_path)))
    }
    stop("parquet reader package (arrow or nanoparquet) is required to read .parquet input")
  }
  return(utils::read.csv(input_path, stringsAsFactors = FALSE))
}

build_panel_dataset <- function(df, min_history_days = 28L) {
  df$date_parsed <- as.Date(as.character(df$date), format = "%Y-%m-%d")
  df <- df[order(df$sku, df$date_parsed), , drop = FALSE]
  skus <- unique(df$sku)

  feat_rows <- list()
  meta_rows <- list()
  row_idx <- 0L

  for (sku in skus) {
    sub <- df[df$sku == sku, , drop = FALSE]
    n <- nrow(sub)
    if (n <= min_history_days) {
      next
    }

    units_vec <- pmax(0.0, as.double(sub$units_sold))
    for (t in (min_history_days + 1L):n) {
      hist_before <- units_vec[seq_len(t - 1L)]
      x_mat <- build_demand_feature_row(
        history_units = hist_before,
        forecast_date = as.character(sub$date[[t]]),
        category_slug = as.character(sub$category_slug[[t]]),
        unit_price_idr = as.double(sub$avg_unit_price_idr[[t]]),
        discount_rate = as.double(sub$avg_discount_ratio[[t]]),
        is_flash_sale = isTRUE(as.logical(sub$is_flash_sale_day[[t]])),
        horizon_day = 1L
      )
      sn <- predict_demand_seasonal_naive(hist_before, horizon_days = 1L)
      ets <- predict_demand_ets(hist_before, horizon_days = 1L)

      row_idx <- row_idx + 1L
      feat_rows[[row_idx]] <- x_mat[1L, ]
      meta_rows[[row_idx]] <- list(
        date = as.character(sub$date[[t]]),
        sku = as.character(sku),
        y_true = units_vec[[t]],
        sn_lo = sn$lower[[1L]],
        sn_md = sn$median[[1L]],
        sn_hi = sn$upper[[1L]],
        ets_lo = ets$lower[[1L]],
        ets_md = ets$median[[1L]],
        ets_hi = ets$upper[[1L]]
      )
    }
  }

  x_all <- do.call(rbind, feat_rows)
  colnames(x_all) <- demand_feature_names()
  meta_df <- data.frame(
    date = vapply(meta_rows, function(r) {
      return(r$date)
    }, character(1)),
    sku = vapply(meta_rows, function(r) {
      return(r$sku)
    }, character(1)),
    y_true = vapply(meta_rows, function(r) {
      return(r$y_true)
    }, numeric(1)),
    sn_lo = vapply(meta_rows, function(r) {
      return(r$sn_lo)
    }, numeric(1)),
    sn_md = vapply(meta_rows, function(r) {
      return(r$sn_md)
    }, numeric(1)),
    sn_hi = vapply(meta_rows, function(r) {
      return(r$sn_hi)
    }, numeric(1)),
    ets_lo = vapply(meta_rows, function(r) {
      return(r$ets_lo)
    }, numeric(1)),
    ets_md = vapply(meta_rows, function(r) {
      return(r$ets_md)
    }, numeric(1)),
    ets_hi = vapply(meta_rows, function(r) {
      return(r$ets_hi)
    }, numeric(1)),
    stringsAsFactors = FALSE
  )

  return(list(x = x_all, meta = meta_df))
}

train_lgb_quantile <- function(x_train, y_train, x_val, y_val, alpha, nrounds = 300L) {
  dtrain <- lightgbm::lgb.Dataset(data = x_train, label = log1p(y_train))
  dval <- lightgbm::lgb.Dataset.create.valid(dtrain, data = x_val, label = log1p(y_val))
  params <- list(
    objective = "quantile",
    alpha = alpha,
    metric = "quantile",
    learning_rate = 0.05,
    num_leaves = 31L,
    min_data_in_leaf = 25L,
    feature_fraction = 0.85,
    bagging_fraction = 0.85,
    bagging_freq = 1L,
    seed = 20261216L,
    verbose = -1L,
    num_threads = 2L
  )

  model <- lightgbm::lgb.train(
    params = params,
    data = dtrain,
    nrounds = as.integer(nrounds),
    valids = list(val = dval),
    early_stopping_rounds = 25L,
    verbose = -1L
  )
  return(model)
}

run_b1_training <- function(input_path, output_dir, max_skus = 200L) {
  dir.create(output_dir, recursive = TRUE, showWarnings = FALSE)
  raw_df <- read_demand_input(input_path)
  unique_skus <- sort(unique(as.character(raw_df$sku)))
  if (length(unique_skus) > max_skus) {
    totals <- stats::aggregate(units_sold ~ sku, data = raw_df, FUN = sum)
    totals <- totals[order(-totals$units_sold), , drop = FALSE]
    keep_skus <- totals$sku[seq_len(as.integer(max_skus))]
    raw_df <- raw_df[raw_df$sku %in% keep_skus, , drop = FALSE]
  }

  panel <- build_panel_dataset(raw_df, min_history_days = 28L)
  all_dates <- sort(unique(panel$meta$date))
  n_dates <- length(all_dates)
  train_cut <- all_dates[[as.integer(floor(n_dates * 0.72))]]
  val_cut <- all_dates[[as.integer(floor(n_dates * 0.86))]]

  idx_train <- which(panel$meta$date <= train_cut)
  idx_val <- which(panel$meta$date > train_cut & panel$meta$date <= val_cut)
  idx_test <- which(panel$meta$date > val_cut)

  m_q10 <- train_lgb_quantile(
    panel$x[idx_train, , drop = FALSE],
    panel$meta$y_true[idx_train],
    panel$x[idx_val, , drop = FALSE],
    panel$meta$y_true[idx_val],
    alpha = 0.10
  )
  m_q50 <- train_lgb_quantile(
    panel$x[idx_train, , drop = FALSE],
    panel$meta$y_true[idx_train],
    panel$x[idx_val, , drop = FALSE],
    panel$meta$y_true[idx_val],
    alpha = 0.50
  )
  m_q90 <- train_lgb_quantile(
    panel$x[idx_train, , drop = FALSE],
    panel$meta$y_true[idx_train],
    panel$x[idx_val, , drop = FALSE],
    panel$meta$y_true[idx_val],
    alpha = 0.90
  )

  x_test <- panel$x[idx_test, , drop = FALSE]
  p10 <- pmax(0.0, expm1(as.double(stats::predict(m_q10, x_test))))
  p50 <- pmax(p10, expm1(as.double(stats::predict(m_q50, x_test))))
  p90 <- pmax(p50, expm1(as.double(stats::predict(m_q90, x_test))))

  test_meta <- panel$meta[idx_test, , drop = FALSE]
  lgb_metrics <- evaluate_demand_predictions(test_meta$y_true, p10, p50, p90)
  sn_metrics <- evaluate_demand_predictions(
    test_meta$y_true,
    test_meta$sn_lo,
    test_meta$sn_md,
    test_meta$sn_hi
  )
  ets_metrics <- evaluate_demand_predictions(
    test_meta$y_true,
    test_meta$ets_lo,
    test_meta$ets_md,
    test_meta$ets_hi
  )
  gate_passed <- passes_b1_promotion_gate(lgb_metrics, sn_metrics, ets_metrics)

  lightgbm::lgb.save(m_q10, file.path(output_dir, "demand_q10.txt"))
  lightgbm::lgb.save(m_q50, file.path(output_dir, "demand_q50.txt"))
  lightgbm::lgb.save(m_q90, file.path(output_dir, "demand_q90.txt"))

  manifest <- list(
    model_id = "kinetix-demand-forecast-lgb",
    model_version = "1.0.0-synthetic",
    format = "lightgbm_text",
    commit_sha = "0000000000000000000000000000000000000000",
    synthetic_training_data = TRUE,
    feature_names = demand_feature_names(),
    model_files = list(
      q10 = "demand_q10.txt",
      q50 = "demand_q50.txt",
      q90 = "demand_q90.txt"
    ),
    split = list(
      train_rows = length(idx_train),
      val_rows = length(idx_val),
      test_rows = length(idx_test),
      train_end_date = train_cut,
      val_end_date = val_cut,
      test_end_date = all_dates[[n_dates]]
    ),
    evaluation = list(
      synthetic = TRUE,
      promotion_gate_passed = gate_passed,
      lightgbm = list(
        wape = lgb_metrics@wape,
        mae = lgb_metrics@mae,
        rmse = lgb_metrics@rmse,
        mean_pinball_loss = lgb_metrics@mean_pinball_loss,
        coverage_80 = lgb_metrics@coverage_80
      ),
      seasonal_naive = list(
        wape = sn_metrics@wape,
        mae = sn_metrics@mae,
        rmse = sn_metrics@rmse,
        mean_pinball_loss = sn_metrics@mean_pinball_loss,
        coverage_80 = sn_metrics@coverage_80
      ),
      ets = list(
        wape = ets_metrics@wape,
        mae = ets_metrics@mae,
        rmse = ets_metrics@rmse,
        mean_pinball_loss = ets_metrics@mean_pinball_loss,
        coverage_80 = ets_metrics@coverage_80
      )
    )
  )

  jsonlite::write_json(
    manifest,
    path = file.path(output_dir, "manifest.json"),
    auto_unbox = TRUE,
    pretty = TRUE
  )
  cat(jsonlite::toJSON(manifest$evaluation, auto_unbox = TRUE, pretty = TRUE), "\n")
  return(invisible(manifest))
}

if (sys.nframe() == 0L) {
  args <- commandArgs(trailingOnly = TRUE)
  if (length(args) < 2L) {
    stop("usage: Rscript train_b1_demand.R <daily_sku_demand.parquet|csv> <output_dir> [max_skus]")
  }
  max_skus_arg <- if (length(args) >= 3L) as.integer(args[[3L]]) else 200L
  run_b1_training(args[[1L]], args[[2L]], max_skus = max_skus_arg)
}
