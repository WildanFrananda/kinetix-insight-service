pinball_loss <- function(y_true, y_pred, alpha) {
  diff <- as.double(y_true) - as.double(y_pred)
  loss <- ifelse(diff >= 0.0, alpha * diff, (alpha - 1.0) * diff)
  return(mean(loss))
}

evaluate_weight_predictions <- function(gold_grams, lower_grams, median_grams, upper_grams) {
  n <- length(gold_grams)
  if (n == 0L || length(lower_grams) != n || length(median_grams) != n || length(upper_grams) != n) {
    stop("weight prediction vectors must have equal non-zero length")
  }

  g_true <- pmax(1.0, as.double(gold_grams))
  g_lo <- pmax(1.0, as.double(lower_grams))
  g_md <- pmax(g_lo, as.double(median_grams))
  g_hi <- pmax(g_md, as.double(upper_grams))

  y_true <- log1p(g_true)
  y_lo <- log1p(g_lo)
  y_md <- log1p(g_md)
  y_hi <- log1p(g_hi)

  pb10 <- pinball_loss(y_true, y_lo, 0.10)
  pb50 <- pinball_loss(y_true, y_md, 0.50)
  pb90 <- pinball_loss(y_true, y_hi, 0.90)
  mean_pb <- (pb10 + pb50 + pb90) / 3.0
  mae_log <- mean(abs(y_true - y_md))
  apes <- sort(abs(g_true - g_md) / g_true)
  mid_idx <- as.integer(ceiling(length(apes) / 2.0))
  med_ape <- apes[[mid_idx]]
  cov80 <- mean(g_true >= g_lo & g_true <= g_hi)

  return(
    new_weight_eval_metrics(
      sample_count = n,
      pinball_q10 = pb10,
      pinball_q50 = pb50,
      pinball_q90 = pb90,
      mean_pinball_loss = mean_pb,
      mae_log1p = mae_log,
      median_ape = med_ape,
      coverage_80 = cov80
    )
  )
}

passes_a2_promotion_gate <- function(model_metrics, baseline_metrics) {
  if (!inherits(model_metrics, "weight_eval_metrics") || !inherits(baseline_metrics, "weight_eval_metrics")) {
    stop("both metrics arguments must be weight_eval_metrics")
  }

  return(
    (model_metrics@mean_pinball_loss < baseline_metrics@mean_pinball_loss) &&
      (model_metrics@mae_log1p < baseline_metrics@mae_log1p) &&
      (model_metrics@coverage_80 >= 0.65)
  )
}

evaluate_category_predictions <- function(gold_slugs, pred_probs_matrix, class_slugs) {
  n <- length(gold_slugs)
  k <- length(class_slugs)
  if (n == 0L || nrow(pred_probs_matrix) != n || ncol(pred_probs_matrix) != k) {
    stop("category prediction dimensions do not match gold_slugs and class_slugs")
  }

  gold_clean <- tolower(trimws(as.character(gold_slugs)))
  top1_preds <- character(n)
  top1_hits <- 0L
  top3_hits <- 0L

  for (i in seq_len(n)) {
    ord <- order(pred_probs_matrix[i, ], decreasing = TRUE)
    top1_preds[[i]] <- class_slugs[[ord[[1L]]]]
    if (identical(top1_preds[[i]], gold_clean[[i]])) {
      top1_hits <- top1_hits + 1L
    }
    top3_set <- class_slugs[ord[seq_len(min(3L, k))]]
    if (gold_clean[[i]] %in% top3_set) {
      top3_hits <- top3_hits + 1L
    }
  }

  per_class <- list()
  active_f1 <- numeric(0)
  for (slug in class_slugs) {
    tp <- sum(gold_clean == slug & top1_preds == slug)
    fp <- sum(gold_clean != slug & top1_preds == slug)
    fn <- sum(gold_clean == slug & top1_preds != slug)
    support <- tp + fn
    prec <- if (tp + fp > 0L) as.double(tp) / as.double(tp + fp) else 0.0
    rec <- if (support > 0L) as.double(tp) / as.double(support) else 0.0
    f1 <- if (prec + rec > 0.0) (2.0 * prec * rec) / (prec + rec) else 0.0

    per_class[[slug]] <- list(
      support = as.integer(support),
      precision = prec,
      recall = rec,
      f1 = f1
    )
    if (support > 0L) {
      active_f1 <- c(active_f1, f1)
    }
  }

  macro_f1 <- if (length(active_f1) > 0L) mean(active_f1) else 0.0

  return(
    new_category_eval_metrics(
      sample_count = n,
      accuracy_top1 = as.double(top1_hits) / as.double(n),
      accuracy_top3 = as.double(top3_hits) / as.double(n),
      macro_f1 = macro_f1,
      per_class = per_class
    )
  )
}

passes_a3_promotion_gate <- function(model_metrics, baseline_metrics) {
  if (!inherits(model_metrics, "category_eval_metrics") || !inherits(baseline_metrics, "category_eval_metrics")) {
    stop("both metrics arguments must be category_eval_metrics")
  }

  return(
    (model_metrics@macro_f1 > baseline_metrics@macro_f1) &&
      (model_metrics@accuracy_top1 > baseline_metrics@accuracy_top1)
  )
}
