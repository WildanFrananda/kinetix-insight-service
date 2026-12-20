log_a5_step <- function(msg) {
  cat(sprintf("[%s] %s\n", format(Sys.time(), "%Y-%m-%dT%H:%M:%SZ", tz = "UTC"), msg))
  utils::flush.console()
  return(invisible(TRUE))
}

normalize_online_retail_df <- function(raw_df) {
  inv_col <- trimws(as.character(raw_df$Invoice))
  sku_col <- toupper(trimws(as.character(raw_df$StockCode)))
  qty_col <- suppressWarnings(as.double(raw_df$Quantity))
  price_col <- suppressWarnings(as.double(raw_df$Price))
  dt_raw <- raw_df$InvoiceDate
  dt_parsed <- if (inherits(dt_raw, c("POSIXct", "POSIXlt", "Date"))) {
    as.Date(dt_raw)
  } else {
    as.Date(substr(as.character(dt_raw), 1L, 10L), format = "%Y-%m-%d")
  }
  cust_raw <- raw_df[["Customer ID"]]
  if (is.null(cust_raw)) {
    cust_raw <- raw_df$CustomerID
  }
  cust_col <- ifelse(is.na(cust_raw), "", trimws(as.character(cust_raw)))
  cust_col <- sub("\\.0$", "", cust_col)
  country_col <- if (!is.null(raw_df$Country)) {
    trimws(as.character(raw_df$Country))
  } else {
    rep("United Kingdom", length(inv_col))
  }

  non_merch <- c("POST", "DOT", "M", "BANK CHARGES", "PADS", "D", "CRUK", "AMAZONFEE", "ADJUST", "ADJUST2", "S")
  valid_row <- !is.na(dt_parsed) &
    !is.na(qty_col) &
    !is.na(price_col) &
    nzchar(inv_col) &
    nzchar(sku_col) &
    !(sku_col %in% non_merch)

  out <- data.frame(
    invoice_id = inv_col[valid_row],
    sku = sku_col[valid_row],
    quantity = qty_col[valid_row],
    invoice_date = format(dt_parsed[valid_row], "%Y-%m-%d"),
    unit_price = price_col[valid_row],
    customer_id = cust_col[valid_row],
    country = country_col[valid_row],
    is_cancellation = startsWith(inv_col[valid_row], "C") | qty_col[valid_row] < 0.0,
    stringsAsFactors = FALSE
  )
  return(out)
}

read_online_retail_ii_xlsx <- function(xlsx_path) {
  if (!requireNamespace("readxl", quietly = TRUE)) {
    stop("readxl package is required to parse online_retail_II.xlsx")
  }
  sheets <- readxl::excel_sheets(xlsx_path)
  frames <- lapply(
    sheets,
    function(sh) {
      log_a5_step(sprintf("Reading sheet '%s' from %s", sh, basename(xlsx_path)))
      return(normalize_online_retail_df(as.data.frame(readxl::read_excel(xlsx_path, sheet = sh))))
    }
  )
  return(do.call(rbind, frames))
}

train_a5_lgb_quantile <- function(x_train, y_train, x_val, y_val, alpha, nrounds = 260L) {
  dtrain <- lightgbm::lgb.Dataset(data = x_train, label = log1p(y_train))
  dval <- lightgbm::lgb.Dataset.create.valid(dtrain, data = x_val, label = log1p(y_val))
  params <- list(
    objective = "quantile",
    alpha = alpha,
    metric = "quantile",
    learning_rate = 0.05,
    num_leaves = 31L,
    min_data_in_leaf = 20L,
    feature_fraction = 0.85,
    bagging_fraction = 0.85,
    bagging_freq = 1L,
    seed = 20261220L,
    verbose = -1L,
    num_threads = 4L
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

build_sku_panel_fast <- function(
  units_vec,
  cal_mat,
  cat_id,
  log_price,
  min_history_days,
  eval_start_idx
) {
  n_days <- length(units_vec)
  n_out <- n_days - min_history_days
  x_sku <- matrix(0.0, nrow = n_out, ncol = length(demand_feature_names()))
  y_sku <- numeric(n_out)
  sn_lo <- numeric(n_out)
  sn_md <- numeric(n_out)
  sn_hi <- numeric(n_out)
  ets_lo <- numeric(n_out)
  ets_md <- numeric(n_out)
  ets_hi <- numeric(n_out)

  for (t in (min_history_days + 1L):n_days) {
    r <- t - min_history_days
    w7 <- units_vec[(t - 7L):(t - 1L)]
    w28_start <- max(1L, t - 28L)
    w28 <- units_vec[w28_start:(t - 1L)]
    mean7 <- mean(w7)
    sd7 <- sqrt(mean((w7 - mean7)^2))
    mean28 <- mean(w28)
    lag14_idx <- max(1L, t - 14L)
    lag28_idx <- max(1L, t - 28L)

    x_sku[r, 1L] <- units_vec[[t - 1L]]
    x_sku[r, 2L] <- units_vec[[t - 7L]]
    x_sku[r, 3L] <- units_vec[[lag14_idx]]
    x_sku[r, 4L] <- units_vec[[lag28_idx]]
    x_sku[r, 5L] <- mean7
    x_sku[r, 6L] <- sd7
    x_sku[r, 7L] <- mean28
    x_sku[r, 8L] <- mean(w28 <= 0.0)
    x_sku[r, 9L] <- max(w28)
    x_sku[r, 10L] <- (mean7 + 0.05) / (mean28 + 0.05)
    x_sku[r, 11L:17L] <- cal_mat[t, ]
    x_sku[r, 18L] <- cat_id
    x_sku[r, 19L] <- log_price
    x_sku[r, 20L] <- 0.0
    x_sku[r, 21L] <- 0.0
    x_sku[r, 22L] <- 1.0

    y_sku[[r]] <- units_vec[[t]]
    if (t >= eval_start_idx) {
      hist_start <- max(1L, t - 84L)
      hist_win <- units_vec[hist_start:(t - 1L)]
      sn <- predict_demand_seasonal_naive(hist_win, horizon_days = 1L)
      ets <- predict_demand_ets(hist_win, horizon_days = 1L)
      sn_lo[[r]] <- sn$lower[[1L]]
      sn_md[[r]] <- sn$median[[1L]]
      sn_hi[[r]] <- sn$upper[[1L]]
      ets_lo[[r]] <- ets$lower[[1L]]
      ets_md[[r]] <- ets$median[[1L]]
      ets_hi[[r]] <- ets$upper[[1L]]
    }
  }

  return(
    list(
      x = x_sku,
      y = y_sku,
      sn_lo = sn_lo,
      sn_md = sn_md,
      sn_hi = sn_hi,
      ets_lo = ets_lo,
      ets_md = ets_md,
      ets_hi = ets_hi
    )
  )
}

benchmark_a5_demand_forecast <- function(tx_df, max_skus = 150L, min_history_days = 28L) {
  log_a5_step(sprintf("Benchmark 1/3: Demand Forecast (top %d SKUs)", as.integer(max_skus)))
  pos <- tx_df[!tx_df$is_cancellation & tx_df$quantity > 0.0 & tx_df$unit_price > 0.0, , drop = FALSE]
  totals <- stats::aggregate(quantity ~ sku, data = pos, FUN = sum)
  totals <- totals[order(-totals$quantity), , drop = FALSE]
  keep_skus <- totals$sku[seq_len(min(nrow(totals), as.integer(max_skus)))]
  pos <- pos[pos$sku %in% keep_skus, , drop = FALSE]

  agg_units <- stats::aggregate(quantity ~ invoice_date + sku, data = pos, FUN = sum)
  agg_price <- stats::aggregate(unit_price ~ sku, data = pos, FUN = stats::median)
  price_map <- stats::setNames(agg_price$unit_price, agg_price$sku)

  all_dates_date <- seq(
    min(as.Date(agg_units$invoice_date)),
    max(as.Date(agg_units$invoice_date)),
    by = "day"
  )
  all_dates <- format(all_dates_date, "%Y-%m-%d")
  n_days <- length(all_dates)

  cal_mat <- matrix(0.0, nrow = n_days, ncol = 7L)
  for (d_idx in seq_len(n_days)) {
    cal <- indonesian_calendar_flags(all_dates[[d_idx]])
    cal_mat[d_idx, ] <- c(
      cal$day_of_week,
      cal$is_weekend,
      cal$is_payday,
      cal$is_twin_date,
      cal$is_harbolnas,
      cal$is_ramadan,
      cal$is_lebaran
    )
  }

  eff_dates <- all_dates[(min_history_days + 1L):n_days]
  n_u <- length(eff_dates)
  train_cut_pos <- max(1L, as.integer(floor(n_u * 0.70)))
  val_cut_pos <- max(2L, as.integer(floor(n_u * 0.85)))
  train_cut <- eff_dates[[train_cut_pos]]
  val_cut <- eff_dates[[val_cut_pos]]
  eval_start_idx <- min_history_days + val_cut_pos + 1L

  cat_id <- as.double(category_slug_to_id("home-furniture"))
  by_sku <- split(seq_len(nrow(agg_units)), agg_units$sku)
  n_skus <- length(keep_skus)

  x_parts <- vector("list", n_skus)
  y_parts <- vector("list", n_skus)
  d_parts <- vector("list", n_skus)
  sn_lo_parts <- vector("list", n_skus)
  sn_md_parts <- vector("list", n_skus)
  sn_hi_parts <- vector("list", n_skus)
  ets_lo_parts <- vector("list", n_skus)
  ets_md_parts <- vector("list", n_skus)
  ets_hi_parts <- vector("list", n_skus)

  for (s_idx in seq_len(n_skus)) {
    sku <- keep_skus[[s_idx]]
    units_vec <- numeric(n_days)
    row_ids <- by_sku[[sku]]
    if (!is.null(row_ids)) {
      hit_idx <- match(agg_units$invoice_date[row_ids], all_dates)
      valid_hits <- !is.na(hit_idx)
      if (any(valid_hits)) {
        units_vec[hit_idx[valid_hits]] <- pmax(0.0, as.double(agg_units$quantity[row_ids[valid_hits]]))
      }
    }
    sku_log_price <- log1p(max(0.0, as.double(price_map[[sku]]) * 20000.0))
    panel_s <- build_sku_panel_fast(
      units_vec = units_vec,
      cal_mat = cal_mat,
      cat_id = cat_id,
      log_price = sku_log_price,
      min_history_days = min_history_days,
      eval_start_idx = eval_start_idx
    )
    x_parts[[s_idx]] <- panel_s$x
    y_parts[[s_idx]] <- panel_s$y
    d_parts[[s_idx]] <- eff_dates
    sn_lo_parts[[s_idx]] <- panel_s$sn_lo
    sn_md_parts[[s_idx]] <- panel_s$sn_md
    sn_hi_parts[[s_idx]] <- panel_s$sn_hi
    ets_lo_parts[[s_idx]] <- panel_s$ets_lo
    ets_md_parts[[s_idx]] <- panel_s$ets_md
    ets_hi_parts[[s_idx]] <- panel_s$ets_hi
  }

  x_all <- do.call(rbind, x_parts)
  colnames(x_all) <- demand_feature_names()
  y_all <- unlist(y_parts, use.names = FALSE)
  dates_vec <- unlist(d_parts, use.names = FALSE)

  idx_train <- which(dates_vec <= train_cut)
  idx_val <- which(dates_vec > train_cut & dates_vec <= val_cut)
  idx_test <- which(dates_vec > val_cut)

  log_a5_step(sprintf(
    "Training Demand LightGBM quantiles (train=%d, val=%d, test=%d)",
    length(idx_train),
    length(idx_val),
    length(idx_test)
  ))

  m_q10 <- train_a5_lgb_quantile(
    x_all[idx_train, , drop = FALSE],
    y_all[idx_train],
    x_all[idx_val, , drop = FALSE],
    y_all[idx_val],
    alpha = 0.10
  )
  m_q50 <- train_a5_lgb_quantile(
    x_all[idx_train, , drop = FALSE],
    y_all[idx_train],
    x_all[idx_val, , drop = FALSE],
    y_all[idx_val],
    alpha = 0.50
  )
  m_q90 <- train_a5_lgb_quantile(
    x_all[idx_train, , drop = FALSE],
    y_all[idx_train],
    x_all[idx_val, , drop = FALSE],
    y_all[idx_val],
    alpha = 0.90
  )

  x_test <- x_all[idx_test, , drop = FALSE]
  p10 <- pmax(0.0, expm1(as.double(stats::predict(m_q10, x_test))))
  p50 <- pmax(p10, expm1(as.double(stats::predict(m_q50, x_test))))
  p90 <- pmax(p50, expm1(as.double(stats::predict(m_q90, x_test))))

  y_test <- y_all[idx_test]
  lgb_m <- evaluate_demand_predictions(y_test, p10, p50, p90)
  sn_m <- evaluate_demand_predictions(
    y_test,
    unlist(sn_lo_parts, use.names = FALSE)[idx_test],
    unlist(sn_md_parts, use.names = FALSE)[idx_test],
    unlist(sn_hi_parts, use.names = FALSE)[idx_test]
  )
  ets_m <- evaluate_demand_predictions(
    y_test,
    unlist(ets_lo_parts, use.names = FALSE)[idx_test],
    unlist(ets_md_parts, use.names = FALSE)[idx_test],
    unlist(ets_hi_parts, use.names = FALSE)[idx_test]
  )

  metric_to_list <- function(m) {
    return(
      list(
        sample_count = m@sample_count,
        wape = m@wape,
        mae = m@mae,
        rmse = m@rmse,
        mean_pinball_loss = m@mean_pinball_loss,
        coverage_80 = m@coverage_80
      )
    )
  }

  return(
    list(
      sku_count = length(keep_skus),
      train_end_date = train_cut,
      val_end_date = val_cut,
      test_end_date = eff_dates[[n_u]],
      promotion_gate_passed = passes_b1_promotion_gate(lgb_m, sn_m, ets_m),
      lightgbm = metric_to_list(lgb_m),
      ets = metric_to_list(ets_m),
      seasonal_naive = metric_to_list(sn_m)
    )
  )
}

build_sparse_cooccurrence <- function(train_baskets) {
  lengths_vec <- vapply(train_baskets, length, integer(1))
  all_items <- unlist(train_baskets, use.names = FALSE)
  freq_tbl <- sort(table(all_items), decreasing = TRUE)
  vocab <- names(freq_tbl)
  popular_items <- vocab

  b_idx <- rep(seq_along(train_baskets), lengths_vec)
  i_idx <- match(all_items, vocab)
  inc_mat <- Matrix::sparseMatrix(
    i = b_idx,
    j = i_idx,
    x = 1.0,
    dims = c(length(train_baskets), length(vocab))
  )
  cooc_mat <- Matrix::crossprod(inc_mat)
  Matrix::diag(cooc_mat) <- 0.0
  cooc_mat <- Matrix::drop0(cooc_mat)

  return(
    list(
      vocab = vocab,
      popular_items = popular_items,
      cooc_mat = cooc_mat
    )
  )
}

predict_sparse_cooc_topk <- function(sparse_index, seed_items, k = 10L) {
  k_int <- max(1L, as.integer(k))
  seeds <- unique(as.character(seed_items))
  seed_idx <- match(seeds, sparse_index$vocab)
  seed_idx <- seed_idx[!is.na(seed_idx)]
  if (length(seed_idx) == 0L) {
    fallback <- sparse_index$popular_items[!(sparse_index$popular_items %in% seeds)]
    return(fallback[seq_len(min(length(fallback), k_int))])
  }

  scores <- as.double(Matrix::colSums(sparse_index$cooc_mat[seed_idx, , drop = FALSE]))
  scores[seed_idx] <- -1.0
  pos_idx <- which(scores > 0.0)
  ranked <- if (length(pos_idx) > 0L) {
    ord <- pos_idx[order(scores[pos_idx], decreasing = TRUE)]
    sparse_index$vocab[ord[seq_len(min(length(ord), k_int))]]
  } else {
    character(0)
  }

  if (length(ranked) < k_int) {
    fallback <- sparse_index$popular_items[!(sparse_index$popular_items %in% c(seeds, ranked))]
    ranked <- c(ranked, fallback)
  }
  return(ranked[seq_len(min(length(ranked), k_int))])
}

predict_item2vec_topk <- function(emb_mat, popular_items, seed_items, k = 10L) {
  k_int <- max(1L, as.integer(k))
  vocab <- rownames(emb_mat)
  present <- intersect(unique(as.character(seed_items)), vocab)
  if (length(present) == 0L) {
    fallback <- popular_items[!(popular_items %in% seed_items)]
    return(fallback[seq_len(min(length(fallback), k_int))])
  }

  query_vec <- colMeans(emb_mat[present, , drop = FALSE])
  q_norm <- sqrt(sum(query_vec^2))
  if (!is.finite(q_norm) || q_norm <= 1e-12) {
    fallback <- popular_items[!(popular_items %in% seed_items)]
    return(fallback[seq_len(min(length(fallback), k_int))])
  }
  query_unit <- query_vec / q_norm
  sims <- as.double(emb_mat %*% query_unit)
  names(sims) <- vocab
  sims[names(sims) %in% seed_items] <- -Inf
  ord <- order(sims, decreasing = TRUE)
  top_cands <- names(sims)[ord[seq_len(min(length(ord), k_int))]]
  top_cands <- top_cands[is.finite(sims[top_cands])]
  if (length(top_cands) < k_int) {
    fallback <- popular_items[!(popular_items %in% c(seed_items, top_cands))]
    top_cands <- c(top_cands, fallback)
  }
  return(top_cands[seq_len(min(length(top_cands), k_int))])
}

benchmark_a5_similar_items <- function(tx_df, k = 10L, max_eval_baskets = 1500L) {
  log_a5_step("Benchmark 2/3: Similar Items / Bought-Together (sparse crossprod + Item2Vec)")
  pos <- tx_df[!tx_df$is_cancellation & tx_df$quantity > 0.0 & tx_df$unit_price > 0.0, , drop = FALSE]
  inv_dates <- stats::aggregate(invoice_date ~ invoice_id, data = pos, FUN = min)
  inv_dates <- inv_dates[order(inv_dates$invoice_date), , drop = FALSE]
  split_idx <- max(1L, as.integer(floor(nrow(inv_dates) * 0.80)))
  cutoff_date <- inv_dates$invoice_date[[split_idx]]

  train_pos <- pos[pos$invoice_date <= cutoff_date, , drop = FALSE]
  test_pos <- pos[pos$invoice_date > cutoff_date, , drop = FALSE]

  train_baskets <- split(train_pos$sku, train_pos$invoice_id)
  train_baskets <- lapply(train_baskets, unique)
  train_baskets <- train_baskets[vapply(train_baskets, length, integer(1)) >= 2L]

  test_baskets <- split(test_pos$sku, test_pos$invoice_id)
  test_baskets <- lapply(test_baskets, unique)
  test_baskets <- test_baskets[vapply(test_baskets, length, integer(1)) >= 2L]
  if (length(test_baskets) > max_eval_baskets) {
    test_baskets <- test_baskets[seq_len(as.integer(max_eval_baskets))]
  }

  sparse_cooc <- build_sparse_cooccurrence(train_baskets)
  n_eval <- length(test_baskets)
  truth_list <- vector("list", n_eval)
  seed_list <- vector("list", n_eval)
  pop_preds <- vector("list", n_eval)
  cooc_preds <- vector("list", n_eval)

  for (i in seq_len(n_eval)) {
    items <- test_baskets[[i]]
    cut_pos <- max(1L, as.integer(floor(length(items) / 2.0)))
    seeds <- items[seq_len(cut_pos)]
    truth <- items[(cut_pos + 1L):length(items)]
    seed_list[[i]] <- seeds
    truth_list[[i]] <- truth
    pop_cand <- sparse_cooc$popular_items[!(sparse_cooc$popular_items %in% seeds)]
    pop_preds[[i]] <- pop_cand[seq_len(min(length(pop_cand), as.integer(k)))]
    cooc_preds[[i]] <- predict_sparse_cooc_topk(sparse_cooc, seeds, k = k)
  }

  pop_m <- evaluate_topk_recommendations(truth_list, pop_preds, k = k)
  cooc_m <- evaluate_topk_recommendations(truth_list, cooc_preds, k = k)

  rank_to_list <- function(m) {
    return(
      list(
        sample_count = m@sample_count,
        k = m@k,
        recall_at_k = m@recall_at_k,
        ndcg_at_k = m@ndcg_at_k,
        hit_rate_at_k = m@hit_rate_at_k
      )
    )
  }

  result <- list(
    cutoff_date = cutoff_date,
    train_baskets = length(train_baskets),
    eval_baskets = n_eval,
    popularity = rank_to_list(pop_m),
    cooccurrence = rank_to_list(cooc_m),
    item2vec = NULL
  )

  if (requireNamespace("word2vec", quietly = TRUE) && length(train_baskets) >= 20L) {
    log_a5_step(sprintf("Training Item2Vec skip-gram on %d baskets", length(train_baskets)))
    sentences <- vapply(
      train_baskets,
      function(items) {
        return(paste(items, collapse = " "))
      },
      character(1)
    )
    w2v_model <- word2vec::word2vec(
      x = sentences,
      type = "skip-gram",
      dim = 32L,
      window = 5L,
      iter = 15L,
      min_count = 2L,
      threads = 4L
    )
    emb <- as.matrix(w2v_model)
    row_norms <- sqrt(rowSums(emb^2))
    row_norms[row_norms <= 1e-12] <- 1.0
    emb_unit <- emb / row_norms

    i2v_preds <- lapply(
      seed_list,
      function(seeds) {
        return(predict_item2vec_topk(emb_unit, sparse_cooc$popular_items, seeds, k = k))
      }
    )
    i2v_m <- evaluate_topk_recommendations(truth_list, i2v_preds, k = k)
    result$item2vec <- rank_to_list(i2v_m)
  }

  return(result)
}

label_churn_cohort <- function(tx_df, cutoff_date, horizon_days = 90L) {
  cutoff <- as.Date(as.character(cutoff_date), format = "%Y-%m-%d")
  cutoff_num <- as.double(cutoff)
  horizon_end <- cutoff + as.integer(horizon_days)
  rfm <- build_pit_rfm_features(tx_df, cutoff_date)
  if (nrow(rfm) == 0L) {
    return(data.frame())
  }

  dates <- as.Date(as.character(tx_df$invoice_date), format = "%Y-%m-%d")
  future_mask <- !is.na(dates) &
    dates > cutoff &
    dates <= horizon_end &
    !tx_df$is_cancellation &
    tx_df$quantity > 0.0 &
    nzchar(tx_df$customer_id)

  first_hit_map <- if (any(future_mask)) {
    tapply(as.double(dates[future_mask]), tx_df$customer_id[future_mask], min)
  } else {
    numeric(0)
  }

  m <- nrow(rfm)
  hit_vals <- first_hit_map[rfm$customer_id]
  returned <- !is.na(hit_vals)
  churned <- ifelse(returned, 0L, 1L)
  surv_time <- ifelse(returned, pmax(1.0, as.double(hit_vals) - cutoff_num), as.double(horizon_days))
  surv_event <- ifelse(returned, 1L, 0L)

  rfm$churned <- as.integer(churned)
  rfm$surv_time <- as.double(surv_time)
  rfm$surv_event <- as.integer(surv_event)
  return(rfm)
}

benchmark_a5_customer_churn <- function(tx_df, horizon_days = 90L) {
  log_a5_step("Benchmark 3/3: Customer Churn / Repeat Purchase (Point-in-Time RFM)")
  named <- tx_df[nzchar(tx_df$customer_id), , drop = FALSE]
  all_dates <- sort(unique(as.Date(named$invoice_date, format = "%Y-%m-%d")))
  min_dt <- min(all_dates)
  max_dt <- max(all_dates)
  span_days <- as.integer(max_dt - min_dt)
  eff_horizon <- min(as.integer(horizon_days), max(14L, as.integer(floor(span_days / 4.0))))

  test_cutoff <- max_dt - eff_horizon
  train_cutoff <- test_cutoff - eff_horizon
  if (train_cutoff <= min_dt + 14L) {
    train_cutoff <- min_dt + max(14L, as.integer(floor(span_days / 3.0)))
    test_cutoff <- max_dt - eff_horizon
  }

  train_cohort <- label_churn_cohort(named, format(train_cutoff, "%Y-%m-%d"), horizon_days = eff_horizon)
  test_cohort <- label_churn_cohort(named, format(test_cutoff, "%Y-%m-%d"), horizon_days = eff_horizon)

  feature_cols <- c(
    "recency_days",
    "frequency_invoices",
    "monetary_total",
    "monetary_mean",
    "distinct_skus",
    "tenure_days",
    "avg_gap_days",
    "return_rate",
    "recent_30d_orders",
    "recent_90d_orders"
  )

  rule_probs <- predict_recency_rule_churn(test_cohort$recency_days, half_life_days = as.double(eff_horizon))
  rule_m <- evaluate_churn_predictions(
    test_cohort$churned,
    rule_probs,
    survival_time = test_cohort$surv_time,
    event_observed = test_cohort$surv_event
  )
  rule_c_index <- compute_harrell_c_index(
    test_cohort$surv_time,
    test_cohort$surv_event,
    1.0 - rule_probs
  )
  rule_m <- new_churn_eval_metrics(
    sample_count = rule_m@sample_count,
    positive_rate = rule_m@positive_rate,
    roc_auc = rule_m@roc_auc,
    pr_auc = rule_m@pr_auc,
    brier_score = rule_m@brier_score,
    c_index = rule_c_index
  )

  x_train <- as.matrix(train_cohort[, feature_cols, drop = FALSE])
  y_train <- as.integer(train_cohort$churned)
  x_test <- as.matrix(test_cohort[, feature_cols, drop = FALSE])

  dtrain <- lightgbm::lgb.Dataset(data = x_train, label = y_train)
  lgb_model <- lightgbm::lgb.train(
    params = list(
      objective = "binary",
      metric = "binary_logloss",
      learning_rate = 0.05,
      num_leaves = 15L,
      min_data_in_leaf = 10L,
      seed = 20261220L,
      verbose = -1L,
      num_threads = 4L
    ),
    data = dtrain,
    nrounds = 120L,
    verbose = -1L
  )
  lgb_probs <- as.double(stats::predict(lgb_model, x_test))
  lgb_m <- evaluate_churn_predictions(
    test_cohort$churned,
    lgb_probs
  )
  lgb_c_index <- compute_harrell_c_index(
    test_cohort$surv_time,
    test_cohort$surv_event,
    1.0 - lgb_probs
  )
  lgb_m <- new_churn_eval_metrics(
    sample_count = lgb_m@sample_count,
    positive_rate = lgb_m@positive_rate,
    roc_auc = lgb_m@roc_auc,
    pr_auc = lgb_m@pr_auc,
    brier_score = lgb_m@brier_score,
    c_index = lgb_c_index
  )

  churn_to_list <- function(m) {
    return(
      list(
        sample_count = m@sample_count,
        positive_rate = m@positive_rate,
        roc_auc = m@roc_auc,
        pr_auc = m@pr_auc,
        brier_score = m@brier_score,
        c_index = m@c_index
      )
    )
  }

  result <- list(
    train_cutoff = format(train_cutoff, "%Y-%m-%d"),
    test_cutoff = format(test_cutoff, "%Y-%m-%d"),
    horizon_days = eff_horizon,
    train_customers = nrow(train_cohort),
    test_customers = nrow(test_cohort),
    recency_rule = churn_to_list(rule_m),
    lightgbm = churn_to_list(lgb_m),
    aorsf_survival = NULL
  )

  if (requireNamespace("aorsf", quietly = TRUE) && nrow(train_cohort) >= 30L) {
    log_a5_step(sprintf("Training aorsf survival forest on %d customers", nrow(train_cohort)))
    surv_train <- train_cohort[, c("surv_time", "surv_event", feature_cols), drop = FALSE]
    surv_test <- test_cohort[, feature_cols, drop = FALSE]
    orsf_fit <- aorsf::orsf(
      data = surv_train,
      formula = survival::Surv(surv_time, surv_event) ~ .,
      n_tree = 200L,
      oobag_pred_type = "none"
    )
    repeat_risk <- as.double(
      stats::predict(orsf_fit, new_data = surv_test, pred_horizon = as.double(eff_horizon), pred_type = "risk")
    )
    churn_prob <- pmax(0.0, pmin(1.0, 1.0 - repeat_risk))
    orsf_m <- evaluate_churn_predictions(
      test_cohort$churned,
      churn_prob
    )
    orsf_c_index <- compute_harrell_c_index(
      test_cohort$surv_time,
      test_cohort$surv_event,
      repeat_risk
    )
    orsf_m <- new_churn_eval_metrics(
      sample_count = orsf_m@sample_count,
      positive_rate = orsf_m@positive_rate,
      roc_auc = orsf_m@roc_auc,
      pr_auc = orsf_m@pr_auc,
      brier_score = orsf_m@brier_score,
      c_index = orsf_c_index
    )
    result$aorsf_survival <- churn_to_list(orsf_m)
  }

  return(result)
}

render_a5_article <- function(results, output_path) {
  df_res <- results$demand_forecast
  si_res <- results$similar_items
  ch_res <- results$customer_churn

  lines <- c(
    "# A5 Benchmark: Testing Kinetix Track B Methods on Real Human E-Commerce Behaviour (Online Retail II)",
    "",
    "## Executive Summary",
    "",
    paste0(
      "This benchmark evaluates Kinetix Insight Service's pure-R Track B algorithms on ",
      results$dataset$cleaned_rows,
      " real transactions from the UCI Online Retail II dataset (CC BY 4.0, 2009-2011) ",
      "using strict point-in-time temporal splits with zero future leakage."
    ),
    "",
    "## 1. Demand Forecast (Real Human Demand vs Track C Synthetic)",
    "",
    "| Model | WAPE | MAE | RMSE | Mean Pinball Loss | Coverage 80% |",
    "| --- | ---: | ---: | ---: | ---: | ---: |",
    sprintf(
      "| **Global LightGBM (Pure R)** | %.4f | %.4f | %.4f | %.4f | %.2f%% |",
      df_res$lightgbm$wape,
      df_res$lightgbm$mae,
      df_res$lightgbm$rmse,
      df_res$lightgbm$mean_pinball_loss,
      df_res$lightgbm$coverage_80 * 100.0
    ),
    sprintf(
      "| ETS Baseline (Pure R) | %.4f | %.4f | %.4f | %.4f | %.2f%% |",
      df_res$ets$wape,
      df_res$ets$mae,
      df_res$ets$rmse,
      df_res$ets$mean_pinball_loss,
      df_res$ets$coverage_80 * 100.0
    ),
    sprintf(
      "| Seasonal Naive (7-day) | %.4f | %.4f | %.4f | %.4f | %.2f%% |",
      df_res$seasonal_naive$wape,
      df_res$seasonal_naive$mae,
      df_res$seasonal_naive$rmse,
      df_res$seasonal_naive$mean_pinball_loss,
      df_res$seasonal_naive$coverage_80 * 100.0
    ),
    "",
    "## 2. Similar Items & Bought-Together (Future Holdout Baskets)",
    "",
    "| Model | Recall@10 | NDCG@10 | HitRate@10 |",
    "| --- | ---: | ---: | ---: |",
    sprintf(
      "| Popularity Baseline | %.4f | %.4f | %.4f |",
      si_res$popularity$recall_at_k,
      si_res$popularity$ndcg_at_k,
      si_res$popularity$hit_rate_at_k
    ),
    sprintf(
      "| Co-Occurrence Baseline | %.4f | %.4f | %.4f |",
      si_res$cooccurrence$recall_at_k,
      si_res$cooccurrence$ndcg_at_k,
      si_res$cooccurrence$hit_rate_at_k
    )
  )

  if (!is.null(si_res$item2vec)) {
    lines <- c(
      lines,
      sprintf(
        "| **Item2Vec (`word2vec`)** | %.4f | %.4f | %.4f |",
        si_res$item2vec$recall_at_k,
        si_res$item2vec$ndcg_at_k,
        si_res$item2vec$hit_rate_at_k
      )
    )
  }

  lines <- c(
    lines,
    "",
    "## 3. Customer Churn / Repeat Purchase (Point-in-Time RFM)",
    "",
    "| Model | ROC-AUC | PR-AUC | Brier Score | C-Index |",
    "| --- | ---: | ---: | ---: | ---: |",
    sprintf(
      "| Recency Rule Baseline | %.4f | %.4f | %.4f | %.4f |",
      ch_res$recency_rule$roc_auc,
      ch_res$recency_rule$pr_auc,
      ch_res$recency_rule$brier_score,
      ch_res$recency_rule$c_index
    ),
    sprintf(
      "| **LightGBM Churn (Pure R)** | %.4f | %.4f | %.4f | %.4f |",
      ch_res$lightgbm$roc_auc,
      ch_res$lightgbm$pr_auc,
      ch_res$lightgbm$brier_score,
      ch_res$lightgbm$c_index
    )
  )

  if (!is.null(ch_res$aorsf_survival)) {
    lines <- c(
      lines,
      sprintf(
        "| **Oblique Random Survival Forest (`aorsf`)** | %.4f | %.4f | %.4f | %.4f |",
        ch_res$aorsf_survival$roc_auc,
        ch_res$aorsf_survival$pr_auc,
        ch_res$aorsf_survival$brier_score,
        ch_res$aorsf_survival$c_index
      )
    )
  }

  lines <- c(
    lines,
    "",
    "## Attribution and Licence",
    "",
    "- Source dataset: Chen, D. (2019). *Online Retail II* [Dataset]. UCI Machine Learning Repository (CC BY 4.0).",
    "- Benchmark code: `WildanFrananda/kinetix-insight-service` (Apache-2.0)."
  )

  writeLines(lines, con = output_path, useBytes = TRUE)
  return(invisible(output_path))
}

run_a5_benchmark_from_df <- function(
  tx_df,
  output_dir,
  max_skus = 150L,
  min_history_days = 28L,
  horizon_days = 90L,
  max_eval_baskets = 1500L
) {
  dir.create(output_dir, recursive = TRUE, showWarnings = FALSE)
  demand_res <- benchmark_a5_demand_forecast(
    tx_df,
    max_skus = max_skus,
    min_history_days = min_history_days
  )
  similar_res <- benchmark_a5_similar_items(
    tx_df,
    k = 10L,
    max_eval_baskets = max_eval_baskets
  )
  churn_res <- benchmark_a5_customer_churn(
    tx_df,
    horizon_days = horizon_days
  )

  results <- list(
    benchmark = "A5-online-retail-ii",
    synthetic = FALSE,
    licence = "CC-BY-4.0",
    dataset = list(
      name = "Online Retail II (UCI)",
      cleaned_rows = nrow(tx_df),
      date_min = min(tx_df$invoice_date),
      date_max = max(tx_df$invoice_date),
      unique_skus = length(unique(tx_df$sku)),
      unique_customers = length(unique(tx_df$customer_id[nzchar(tx_df$customer_id)]))
    ),
    demand_forecast = demand_res,
    similar_items = similar_res,
    customer_churn = churn_res
  )

  jsonlite::write_json(
    results,
    path = file.path(output_dir, "a5_benchmark_results.json"),
    auto_unbox = TRUE,
    pretty = TRUE
  )
  render_a5_article(results, file.path(output_dir, "ARTICLE.md"))
  log_a5_step("A5 benchmark complete")
  return(results)
}

if (sys.nframe() == 0L) {
  args <- commandArgs(trailingOnly = TRUE)
  if (length(args) < 3L) {
    stop("usage: Rscript run_a5_kaggle.R <repo_root> <online_retail_II.xlsx> <output_dir>")
  }
  repo_root <- args[[1L]]
  xlsx_path <- args[[2L]]
  output_dir <- args[[3L]]
  source(file.path(repo_root, "R", "bootstrap.R"), local = FALSE, encoding = "UTF-8")
  load_service_sources(repo_root)
  tx_df <- read_online_retail_ii_xlsx(xlsx_path)
  res <- run_a5_benchmark_from_df(tx_df, output_dir)
  cat(jsonlite::toJSON(res, auto_unbox = TRUE, pretty = TRUE), "\n")
}
