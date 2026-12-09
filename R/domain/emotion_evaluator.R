evaluate_emotion_predictions <- function(gold_emotions, pred_probs_matrix, class_labels = review_emotion_labels()) {
  n <- length(gold_emotions)
  k <- length(class_labels)
  if (n == 0L || nrow(pred_probs_matrix) != n || ncol(pred_probs_matrix) != k) {
    stop("emotion prediction dimensions do not match gold_emotions and class_labels")
  }

  gold_clean <- tolower(trimws(as.character(gold_emotions)))
  preds <- character(n)
  hits <- 0L
  for (i in seq_len(n)) {
    best_idx <- which.max(pred_probs_matrix[i, ])
    preds[[i]] <- class_labels[[best_idx]]
    if (identical(preds[[i]], gold_clean[[i]])) {
      hits <- hits + 1L
    }
  }

  per_emotion <- list()
  active_f1 <- numeric(0)
  for (em in class_labels) {
    tp <- sum(gold_clean == em & preds == em)
    fp <- sum(gold_clean != em & preds == em)
    fn <- sum(gold_clean == em & preds != em)
    support <- tp + fn
    prec <- if (tp + fp > 0L) as.double(tp) / as.double(tp + fp) else 0.0
    rec <- if (support > 0L) as.double(tp) / as.double(support) else 0.0
    f1 <- if (prec + rec > 0.0) (2.0 * prec * rec) / (prec + rec) else 0.0

    per_emotion[[em]] <- list(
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
  acc <- as.double(hits) / as.double(n)

  return(
    new_emotion_eval_metrics(
      sample_count = n,
      accuracy = acc,
      macro_f1 = macro_f1,
      per_emotion = per_emotion
    )
  )
}

passes_a4_promotion_gate <- function(model_metrics, baseline_metrics) {
  if (!inherits(model_metrics, "emotion_eval_metrics") || !inherits(baseline_metrics, "emotion_eval_metrics")) {
    stop("both metrics arguments must be emotion_eval_metrics")
  }

  return(
    (model_metrics@macro_f1 > baseline_metrics@macro_f1) &&
      (model_metrics@accuracy >= baseline_metrics@accuracy)
  )
}
