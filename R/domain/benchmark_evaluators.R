evaluate_topk_recommendations <- function(ground_truth_list, predicted_list, k = 10L) {
  n <- length(ground_truth_list)
  k_int <- max(1L, as.integer(k))
  if (n == 0L || length(predicted_list) != n) {
    stop("ground_truth_list and predicted_list must have equal non-zero length")
  }

  recalls <- numeric(n)
  ndcgs <- numeric(n)
  hits <- numeric(n)

  for (i in seq_len(n)) {
    truth <- unique(as.character(ground_truth_list[[i]]))
    truth <- truth[nzchar(truth)]
    preds <- unique(as.character(predicted_list[[i]]))
    preds <- preds[nzchar(preds)]
    top_preds <- preds[seq_len(min(length(preds), k_int))]

    if (length(truth) == 0L) {
      recalls[[i]] <- 0.0
      ndcgs[[i]] <- 0.0
      hits[[i]] <- 0.0
      next
    }

    matched <- top_preds %in% truth
    hit_count <- sum(matched)
    recalls[[i]] <- as.double(hit_count) / as.double(length(truth))
    hits[[i]] <- if (hit_count > 0L) 1.0 else 0.0

    dcg <- if (length(top_preds) > 0L) {
      sum(as.double(matched) / log2(seq_along(top_preds) + 1.0))
    } else {
      0.0
    }
    ideal_len <- min(length(truth), k_int)
    idcg <- sum(1.0 / log2(seq_len(ideal_len) + 1.0))
    ndcgs[[i]] <- if (idcg > 0.0) dcg / idcg else 0.0
  }

  return(
    new_ranking_eval_metrics(
      sample_count = n,
      k = k_int,
      recall_at_k = mean(recalls),
      ndcg_at_k = mean(ndcgs),
      hit_rate_at_k = mean(hits)
    )
  )
}

compute_roc_auc <- function(y_true, pred_prob) {
  y <- as.integer(y_true > 0)
  p <- as.double(pred_prob)
  n_pos <- sum(y == 1L)
  n_neg <- sum(y == 0L)
  if (n_pos == 0L || n_neg == 0L) {
    return(0.5)
  }

  ranks <- rank(p, ties.method = "average")
  sum_pos_ranks <- sum(ranks[y == 1L])
  auc <- (sum_pos_ranks - (as.double(n_pos) * (as.double(n_pos) + 1.0) / 2.0)) /
    (as.double(n_pos) * as.double(n_neg))
  return(max(0.0, min(1.0, auc)))
}

compute_pr_auc <- function(y_true, pred_prob) {
  y <- as.integer(y_true > 0)
  p <- as.double(pred_prob)
  n_pos <- sum(y == 1L)
  if (n_pos == 0L) {
    return(0.0)
  }

  ord <- order(p, decreasing = TRUE)
  y_ord <- y[ord]
  tp <- cumsum(y_ord == 1L)
  prec <- as.double(tp) / as.double(seq_along(y_ord))
  ap <- sum(prec[y_ord == 1L]) / as.double(n_pos)
  return(max(0.0, min(1.0, ap)))
}

compute_harrell_c_index <- function(survival_time, event_observed, risk_score) {
  time_vec <- as.double(survival_time)
  ev_vec <- as.integer(event_observed > 0)
  risk_vec <- as.double(risk_score)
  n <- length(time_vec)
  if (n < 2L || sum(ev_vec == 1L) == 0L) {
    return(0.5)
  }

  concordant <- 0.0
  comparable <- 0.0
  ev_indices <- which(ev_vec == 1L)
  for (i in ev_indices) {
    ti <- time_vec[[i]]
    ri <- risk_vec[[i]]
    longer <- which(time_vec > ti)
    if (length(longer) == 0L) {
      next
    }
    rj <- risk_vec[longer]
    comparable <- comparable + as.double(length(longer))
    concordant <- concordant + sum(ri > rj) + 0.5 * sum(ri == rj)
  }

  if (comparable <= 0.0) {
    return(0.5)
  }
  return(max(0.0, min(1.0, concordant / comparable)))
}

evaluate_churn_predictions <- function(
  y_true,
  pred_prob,
  survival_time = NULL,
  event_observed = NULL
) {
  n <- length(y_true)
  if (n == 0L || length(pred_prob) != n) {
    stop("y_true and pred_prob must have equal non-zero length")
  }

  y <- as.integer(y_true > 0)
  p <- pmax(0.0, pmin(1.0, as.double(pred_prob)))
  roc_val <- compute_roc_auc(y, p)
  pr_val <- compute_pr_auc(y, p)
  brier_val <- mean((p - as.double(y))^2)
  c_val <- if (!is.null(survival_time) && !is.null(event_observed)) {
    compute_harrell_c_index(survival_time, event_observed, p)
  } else {
    roc_val
  }

  return(
    new_churn_eval_metrics(
      sample_count = n,
      positive_rate = mean(as.double(y)),
      roc_auc = roc_val,
      pr_auc = pr_val,
      brier_score = brier_val,
      c_index = c_val
    )
  )
}

build_pit_rfm_features <- function(tx_df, cutoff_date) {
  cutoff <- as.Date(as.character(cutoff_date), format = "%Y-%m-%d")
  if (is.na(cutoff)) {
    stop("cutoff_date must be a valid YYYY-MM-DD date")
  }

  dates <- as.Date(as.character(tx_df$invoice_date), format = "%Y-%m-%d")
  valid_mask <- !is.na(dates) & dates <= cutoff
  if (!any(valid_mask)) {
    return(data.frame())
  }

  hist_df <- tx_df[valid_mask, , drop = FALSE]
  hist_dates_num <- as.double(dates[valid_mask])
  cutoff_num <- as.double(cutoff)
  cust_col <- as.character(hist_df$customer_id)
  non_empty <- nzchar(cust_col)
  if (!any(non_empty)) {
    return(data.frame())
  }

  qty_vec <- as.double(hist_df$quantity)
  price_vec <- as.double(hist_df$unit_price)
  cancel_vec <- as_logical_flag_vec(hist_df$is_cancellation)
  inv_vec <- as.character(hist_df$invoice_id)
  sku_vec <- as.character(hist_df$sku)

  idx_by_cust <- split(which(non_empty), cust_col[non_empty])
  cust_ids <- sort(names(idx_by_cust))
  m <- length(cust_ids)

  recency_days <- numeric(m)
  frequency_invoices <- numeric(m)
  monetary_total <- numeric(m)
  monetary_mean <- numeric(m)
  distinct_skus <- numeric(m)
  tenure_days <- numeric(m)
  avg_gap_days <- numeric(m)
  return_rate <- numeric(m)
  recent_30d_orders <- numeric(m)
  recent_90d_orders <- numeric(m)

  for (idx in seq_len(m)) {
    rows <- idx_by_cust[[cust_ids[[idx]]]]
    is_cancel <- cancel_vec[rows]
    sub_qty <- qty_vec[rows]
    sub_price <- price_vec[rows]
    sub_dates <- hist_dates_num[rows]
    sub_inv <- inv_vec[rows]
    sub_sku <- sku_vec[rows]

    pos_mask <- !is_cancel & sub_qty > 0.0 & sub_price > 0.0
    if (!any(pos_mask)) {
      recency_days[[idx]] <- 365.0
      frequency_invoices[[idx]] <- 0.0
      monetary_total[[idx]] <- 0.0
      monetary_mean[[idx]] <- 0.0
      distinct_skus[[idx]] <- 0.0
      tenure_days[[idx]] <- 0.0
      avg_gap_days[[idx]] <- 365.0
      return_rate[[idx]] <- 1.0
      recent_30d_orders[[idx]] <- 0.0
      recent_90d_orders[[idx]] <- 0.0
      next
    }

    pos_dates <- sub_dates[pos_mask]
    pos_inv <- sub_inv[pos_mask]
    line_rev <- sub_qty[pos_mask] * sub_price[pos_mask]
    n_inv <- length(unique(pos_inv))
    first_dt <- min(pos_dates)
    last_dt <- max(pos_dates)
    rec <- cutoff_num - last_dt
    ten <- cutoff_num - first_dt
    span <- last_dt - first_dt

    recency_days[[idx]] <- max(0.0, rec)
    frequency_invoices[[idx]] <- as.double(n_inv)
    monetary_total[[idx]] <- sum(line_rev)
    monetary_mean[[idx]] <- sum(line_rev) / as.double(n_inv)
    distinct_skus[[idx]] <- as.double(length(unique(sub_sku[pos_mask])))
    tenure_days[[idx]] <- max(0.0, ten)
    avg_gap_days[[idx]] <- if (n_inv > 1L) span / as.double(n_inv - 1L) else max(30.0, ten)
    return_rate[[idx]] <- mean(as.double(is_cancel))

    age_days <- cutoff_num - pos_dates
    recent_30d_orders[[idx]] <- as.double(length(unique(pos_inv[age_days <= 30.0])))
    recent_90d_orders[[idx]] <- as.double(length(unique(pos_inv[age_days <= 90.0])))
  }

  return(
    data.frame(
      customer_id = cust_ids,
      recency_days = recency_days,
      frequency_invoices = frequency_invoices,
      monetary_total = monetary_total,
      monetary_mean = monetary_mean,
      distinct_skus = distinct_skus,
      tenure_days = tenure_days,
      avg_gap_days = avg_gap_days,
      return_rate = return_rate,
      recent_30d_orders = recent_30d_orders,
      recent_90d_orders = recent_90d_orders,
      stringsAsFactors = FALSE
    )
  )
}

as_logical_flag_vec <- function(x) {
  if (is.null(x)) {
    return(logical(0))
  }
  vals <- as.logical(x)
  vals[is.na(vals)] <- FALSE
  return(vals)
}

predict_recency_rule_churn <- function(recency_days, half_life_days = 60.0) {
  rec <- pmax(0.0, as.double(recency_days))
  hl <- max(1.0, as.double(half_life_days))
  probs <- 1.0 - exp(-log(2.0) * (rec / hl))
  return(pmax(0.01, pmin(0.99, probs)))
}

build_cooccurrence_index <- function(basket_list) {
  counts <- new.env(hash = TRUE, parent = emptyenv())
  item_freq <- new.env(hash = TRUE, parent = emptyenv())

  for (basket in basket_list) {
    items <- unique(as.character(basket))
    items <- items[nzchar(items)]
    m <- length(items)
    if (m == 0L) {
      next
    }
    for (it in items) {
      prev <- if (exists(it, envir = item_freq, inherits = FALSE)) {
        get(it, envir = item_freq, inherits = FALSE)
      } else {
        0L
      }
      assign(it, prev + 1L, envir = item_freq)
    }
    if (m < 2L) {
      next
    }
    for (i in seq_len(m - 1L)) {
      a <- items[[i]]
      for (j in (i + 1L):m) {
        b <- items[[j]]
        key_ab <- paste0(a, "\t", b)
        key_ba <- paste0(b, "\t", a)
        for (k in c(key_ab, key_ba)) {
          prev_p <- if (exists(k, envir = counts, inherits = FALSE)) {
            get(k, envir = counts, inherits = FALSE)
          } else {
            0L
          }
          assign(k, prev_p + 1L, envir = counts)
        }
      }
    }
  }

  freq_names <- ls(item_freq, all.names = TRUE)
  freq_vals <- vapply(
    freq_names,
    function(nm) {
      return(get(nm, envir = item_freq, inherits = FALSE))
    },
    integer(1)
  )
  popular_items <- freq_names[order(freq_vals, decreasing = TRUE)]

  pair_keys <- ls(counts, all.names = TRUE)
  neighbors <- new.env(hash = TRUE, parent = emptyenv())
  if (length(pair_keys) > 0L) {
    parts <- strsplit(pair_keys, "\t", fixed = TRUE)
    srcs <- vapply(parts, function(p) {
      return(p[[1L]])
    }, character(1))
    dsts <- vapply(parts, function(p) {
      return(p[[2L]])
    }, character(1))
    vals <- vapply(
      pair_keys,
      function(k) {
        return(get(k, envir = counts, inherits = FALSE))
      },
      integer(1)
    )
    by_src <- split(seq_along(srcs), srcs)
    for (src in names(by_src)) {
      idxs <- by_src[[src]]
      ord <- idxs[order(vals[idxs], decreasing = TRUE)]
      assign(src, dsts[ord], envir = neighbors)
    }
  }

  return(
    list(
      popular_items = popular_items,
      neighbors = neighbors
    )
  )
}

predict_cooccurrence_topk <- function(cooc_index, seed_items, k = 10L) {
  k_int <- max(1L, as.integer(k))
  seeds <- unique(as.character(seed_items))
  score_env <- new.env(hash = TRUE, parent = emptyenv())

  for (s in seeds) {
    if (exists(s, envir = cooc_index$neighbors, inherits = FALSE)) {
      nbrs <- get(s, envir = cooc_index$neighbors, inherits = FALSE)
      lim <- min(length(nbrs), k_int * 3L)
      for (pos in seq_len(lim)) {
        cand <- nbrs[[pos]]
        if (cand %in% seeds) {
          next
        }
        prev <- if (exists(cand, envir = score_env, inherits = FALSE)) {
          get(cand, envir = score_env, inherits = FALSE)
        } else {
          0.0
        }
        assign(cand, prev + (1.0 / as.double(pos)), envir = score_env)
      }
    }
  }

  cands <- ls(score_env, all.names = TRUE)
  ranked <- if (length(cands) > 0L) {
    sc <- vapply(
      cands,
      function(nm) {
        return(get(nm, envir = score_env, inherits = FALSE))
      },
      numeric(1)
    )
    cands[order(sc, decreasing = TRUE)]
  } else {
    character(0)
  }

  if (length(ranked) < k_int) {
    fallback <- cooc_index$popular_items[!(cooc_index$popular_items %in% c(seeds, ranked))]
    ranked <- c(ranked, fallback)
  }

  return(ranked[seq_len(min(length(ranked), k_int))])
}
