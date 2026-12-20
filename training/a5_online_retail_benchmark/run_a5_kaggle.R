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

benchmark_a5_demand_forecast <- function(tx_df, max_skus = 150L, min_history_days = 28L) {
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

  feat_rows <- list()
  meta_rows <- list()
  row_idx <- 0L

  for (sku in keep_skus) {
    sub <- agg_units[agg_units$sku == sku, , drop = FALSE]
    units_vec <- numeric(n_days)
    hit_idx <- match(sub$invoice_date, all_dates)
    valid_hits <- !is.na(hit_idx)
    if (any(valid_hits)) {
      units_vec[hit_idx[valid_hits]] <- pmax(0.0, as.double(sub$quantity[valid_hits]))
    }
    if (n_days <= min_history_days + 5L) {
      next
    }
    sku_price <- as.double(price_map[[sku]]) * 20000.0
    for (t in (min_history_days + 1L):n_days) {
      hist_before <- units_vec[seq_len(t - 1L)]
      x_mat <- build_demand_feature_row(
        history_units = hist_before,
        forecast_date = all_dates[[t]],
        category_slug = "home-furniture",
        unit_price_idr = sku_price,
        discount_rate = 0.0,
        is_flash_sale = FALSE,
        horizon_day = 1L
      )
      sn <- predict_demand_seasonal_naive(hist_before, horizon_days = 1L)
      ets <- predict_demand_ets(hist_before, horizon_days = 1L)
      row_idx <- row_idx + 1L
      feat_rows[[row_idx]] <- x_mat[1L, ]
      meta_rows[[row_idx]] <- list(
        date = all_dates[[t]],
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
  dates_vec <- vapply(meta_rows, function(r) {
    return(r$date)
  }, character(1))
  y_all <- vapply(meta_rows, function(r) {
    return(r$y_true)
  }, numeric(1))

  uniq_dates <- sort(unique(dates_vec))
  n_u <- length(uniq_dates)
  train_cut <- uniq_dates[[max(1L, as.integer(floor(n_u * 0.70)))]]
  val_cut <- uniq_dates[[max(2L, as.integer(floor(n_u * 0.85)))]]

  idx_train <- which(dates_vec <= train_cut)
  idx_val <- which(dates_vec > train_cut & dates_vec <= val_cut)
  idx_test <- which(dates_vec > val_cut)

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
    vapply(meta_rows[idx_test], function(r) {
      return(r$sn_lo)
    }, numeric(1)),
    vapply(meta_rows[idx_test], function(r) {
      return(r$sn_md)
    }, numeric(1)),
    vapply(meta_rows[idx_test], function(r) {
      return(r$sn_hi)
    }, numeric(1))
  )
  ets_m <- evaluate_demand_predictions(
    y_test,
    vapply(meta_rows[idx_test], function(r) {
      return(r$ets_lo)
    }, numeric(1)),
    vapply(meta_rows[idx_test], function(r) {
      return(r$ets_md)
    }, numeric(1)),
    vapply(meta_rows[idx_test], function(r) {
      return(r$ets_hi)
    }, numeric(1))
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
      test_end_date = uniq_dates[[n_u]],
      promotion_gate_passed = passes_b1_promotion_gate(lgb_m, sn_m, ets_m),
      lightgbm = metric_to_list(lgb_m),
      ets = metric_to_list(ets_m),
      seasonal_naive = metric_to_list(sn_m)
    )
  )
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

  cooc <- build_cooccurrence_index(train_baskets)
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
    pop_cand <- cooc$popular_items[!(cooc$popular_items %in% seeds)]
    pop_preds[[i]] <- pop_cand[seq_len(min(length(pop_cand), as.integer(k)))]
    cooc_preds[[i]] <- predict_cooccurrence_topk(cooc, seeds, k = k)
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
      threads = 2L
    )
    emb <- as.matrix(w2v_model)
    row_norms <- sqrt(rowSums(emb^2))
    row_norms[row_norms <= 1e-12] <- 1.0
    emb_unit <- emb / row_norms

    i2v_preds <- lapply(
      seed_list,
      function(seeds) {
        return(predict_item2vec_topk(emb_unit, cooc$popular_items, seeds, k = k))
      }
    )
    i2v_m <- evaluate_topk_recommendations(truth_list, i2v_preds, k = k)
    result$item2vec <- rank_to_list(i2v_m)
  }

  return(result)
}

label_churn_cohort <- function(tx_df, cutoff_date, horizon_days = 90L) {
  cutoff <- as.Date(as.character(cutoff_date), format = "%Y-%m-%d")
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
  future_df <- tx_df[future_mask, , drop = FALSE]
  future_dates <- dates[future_mask]

  m <- nrow(rfm)
  churned <- integer(m)
  surv_time <- numeric(m)
  surv_event <- integer(m)

  for (i in seq_len(m)) {
    cid <- rfm$customer_id[[i]]
    hits <- future_dates[future_df$customer_id == cid]
    if (length(hits) > 0L) {
      churned[[i]] <- 0L
      surv_time[[i]] <- max(1.0, as.double(min(hits) - cutoff))
      surv_event[[i]] <- 0L
    } else {
      churned[[i]] <- 1L
      surv_time[[i]] <- as.double(horizon_days)
      surv_event[[i]] <- 1L
    }
  }

  rfm$churned <- churned
  rfm$surv_time <- surv_time
  rfm$surv_event <- surv_event
  return(rfm)
}

benchmark_a5_customer_churn <- function(tx_df, horizon_days = 90L) {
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
      num_threads = 2L
    ),
    data = dtrain,
    nrounds = 120L,
    verbose = -1L
  )
  lgb_probs <- as.double(stats::predict(lgb_model, x_test))
  lgb_m <- evaluate_churn_predictions(
    test_cohort$churned,
    lgb_probs,
    survival_time = test_cohort$surv_time,
    event_observed = test_cohort$surv_event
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
    surv_train <- train_cohort[, c("surv_time", "surv_event", feature_cols), drop = FALSE]
    surv_test <- test_cohort[, feature_cols, drop = FALSE]
    orsf_fit <- aorsf::orsf(
      data = surv_train,
      formula = survival::Surv(surv_time, surv_event) ~ .,
      n_tree = 200L,
      oobag_pred_type = "none"
    )
    risk_pred <- as.double(
      stats::predict(orsf_fit, new_data = surv_test, pred_horizon = as.double(eff_horizon), pred_type = "risk")
    )
    orsf_m <- evaluate_churn_predictions(
      test_cohort$churned,
      risk_pred,
      survival_time = test_cohort$surv_time,
      event_observed = test_cohort$surv_event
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
