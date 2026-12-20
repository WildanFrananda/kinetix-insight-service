testthat::test_that("ranking and churn evaluators produce exact metrics on known fixtures", {
  truth <- list(c("A", "B"), c("C", "D"))
  preds <- list(c("A", "X", "B"), c("Z", "Y", "W"))
  rank_m <- evaluate_topk_recommendations(truth, preds, k = 3L)

  testthat::expect_true(inherits(rank_m, "ranking_eval_metrics"))
  testthat::expect_equal(rank_m@sample_count, 2L)
  testthat::expect_equal(rank_m@recall_at_k, 0.5)
  testthat::expect_equal(rank_m@hit_rate_at_k, 0.5)
  testthat::expect_true(rank_m@ndcg_at_k > 0.4 && rank_m@ndcg_at_k < 0.5)

  y <- c(1L, 1L, 0L, 0L)
  p_perfect <- c(0.95, 0.85, 0.15, 0.05)
  churn_m <- evaluate_churn_predictions(
    y,
    p_perfect,
    survival_time = c(10.0, 20.0, 60.0, 90.0),
    event_observed = y
  )
  testthat::expect_true(inherits(churn_m, "churn_eval_metrics"))
  testthat::expect_equal(churn_m@roc_auc, 1.0)
  testthat::expect_equal(churn_m@pr_auc, 1.0)
  testthat::expect_equal(churn_m@c_index, 1.0)
  testthat::expect_true(churn_m@brier_score < 0.03)
})

testthat::test_that("point-in-time RFM features have strictly zero future leakage", {
  base_tx <- data.frame(
    invoice_id = c("INV1", "INV2", "INV3"),
    sku = c("SKU1", "SKU2", "SKU1"),
    quantity = c(2.0, 1.0, 5.0),
    invoice_date = c("2026-01-10", "2026-02-01", "2026-03-15"),
    unit_price = c(10.0, 20.0, 100.0),
    customer_id = c("C1", "C1", "C1"),
    country = c("United Kingdom", "United Kingdom", "United Kingdom"),
    is_cancellation = c(FALSE, FALSE, FALSE),
    stringsAsFactors = FALSE
  )

  rfm_before <- build_pit_rfm_features(base_tx[1:2, , drop = FALSE], "2026-02-15")
  rfm_with_future <- build_pit_rfm_features(base_tx, "2026-02-15")

  testthat::expect_equal(rfm_before, rfm_with_future)
  testthat::expect_equal(rfm_before$recency_days[[1L]], 14.0)
  testthat::expect_equal(rfm_before$frequency_invoices[[1L]], 2.0)
  testthat::expect_equal(rfm_before$monetary_total[[1L]], 40.0)
})

testthat::test_that("co-occurrence index ranks paired items ahead of unrelated items", {
  baskets <- list(
    c("TEA", "MUG", "SPOON"),
    c("TEA", "MUG"),
    c("TEA", "MUG", "BISCUIT"),
    c("LAMP", "BULB"),
    c("LAMP", "BULB")
  )
  idx <- build_cooccurrence_index(baskets)
  recs <- predict_cooccurrence_topk(idx, c("TEA"), k = 3L)
  testthat::expect_equal(recs[[1L]], "MUG")
  testthat::expect_false("TEA" %in% recs)
})

testthat::test_that("A5 benchmark pipeline runs end-to-end across forecast, similar items, and churn with zero .rds", {
  source(
    file.path(insight_repo_root, "training", "a5_online_retail_benchmark", "run_a5_kaggle.R"),
    local = TRUE,
    encoding = "UTF-8"
  )

  set.seed(20261220L)
  n_days <- 110L
  start_dt <- as.Date("2026-01-01")
  skus <- c("SKU_A", "SKU_B", "SKU_C", "SKU_D", "SKU_E", "SKU_F")
  custs <- sprintf("C%03d", seq_len(40L))

  rows <- list()
  k_row <- 0L
  inv_seq <- 1L
  for (d in seq_len(n_days)) {
    dt_str <- format(start_dt + (d - 1L), "%Y-%m-%d")
    for (b in seq_len(6L)) {
      inv_id <- sprintf("INV%05d", inv_seq)
      inv_seq <- inv_seq + 1L
      cid <- custs[[((d + b) %% length(custs)) + 1L]]
      pair_base <- if ((b %% 2L) == 0L) c("SKU_A", "SKU_B", "SKU_C") else c("SKU_D", "SKU_E", "SKU_F")
      for (sku in pair_base) {
        k_row <- k_row + 1L
        rows[[k_row]] <- data.frame(
          Invoice = inv_id,
          StockCode = sku,
          Quantity = as.double(1L + ((d + b) %% 4L)),
          InvoiceDate = dt_str,
          Price = 5.5,
          CustomerID = cid,
          Country = "United Kingdom",
          stringsAsFactors = FALSE
        )
      }
    }
  }
  raw_df <- do.call(rbind, rows)
  tx_df <- normalize_online_retail_df(raw_df)

  out_dir <- tempfile("a5-bench-")
  dir.create(out_dir, recursive = TRUE)
  on.exit(unlink(out_dir, recursive = TRUE), add = TRUE)

  res <- run_a5_benchmark_from_df(
    tx_df,
    output_dir = out_dir,
    max_skus = 6L,
    min_history_days = 14L,
    horizon_days = 21L,
    max_eval_baskets = 200L
  )

  testthat::expect_equal(res$benchmark, "A5-online-retail-ii")
  testthat::expect_false(isTRUE(res$synthetic))
  testthat::expect_true(is.finite(res$demand_forecast$lightgbm$wape))
  testthat::expect_true(is.finite(res$similar_items$cooccurrence$recall_at_k))
  testthat::expect_true(res$similar_items$cooccurrence$hit_rate_at_k > 0.5)
  testthat::expect_true(is.finite(res$customer_churn$lightgbm$roc_auc))

  testthat::expect_true(file.exists(file.path(out_dir, "a5_benchmark_results.json")))
  testthat::expect_true(file.exists(file.path(out_dir, "ARTICLE.md")))
  testthat::expect_equal(length(list.files(out_dir, pattern = "\\.rds$", recursive = TRUE, ignore.case = TRUE)), 0L)
})
