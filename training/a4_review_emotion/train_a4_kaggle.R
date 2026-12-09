log_a4_stage <- function(msg) {
  ts <- format(Sys.time(), tz = "UTC", format = "%Y-%m-%dT%H:%M:%SZ")
  cat(sprintf("[%s] %s\n", ts, msg))
  utils::flush.console()
  return(invisible(TRUE))
}

prepare_prdect_dataframe <- function(raw_df, seed = 42L) {
  if (!all(c("Customer Review", "Emotion") %in% names(raw_df))) {
    stop("PRDECT-ID dataset must contain 'Customer Review' and 'Emotion' columns", call. = FALSE)
  }

  valid_emotions <- review_emotion_labels()
  reviews <- as.character(raw_df[["Customer Review"]])
  emotions <- tolower(trimws(as.character(raw_df[["Emotion"]])))
  sentiments <- if ("Sentiment" %in% names(raw_df)) {
    tolower(trimws(as.character(raw_df[["Sentiment"]])))
  } else {
    vapply(emotions, emotion_to_sentiment, "")
  }
  categories <- if ("Category" %in% names(raw_df)) {
    as.character(raw_df[["Category"]])
  } else {
    rep("", nrow(raw_df))
  }

  norm_texts <- vapply(reviews, normalize_review_text, "")
  keep <- !is.na(reviews) & nzchar(norm_texts) & (emotions %in% valid_emotions)

  df <- data.frame(
    review_text = reviews[keep],
    norm_text = norm_texts[keep],
    emotion = emotions[keep],
    sentiment = sentiments[keep],
    category = categories[keep],
    stringsAsFactors = FALSE
  )

  df <- df[!duplicated(df$norm_text), , drop = FALSE]
  rownames(df) <- NULL

  set.seed(as.integer(seed))
  splits <- rep("train", nrow(df))
  for (em in valid_emotions) {
    idx <- which(df$emotion == em)
    if (length(idx) < 3L) {
      next
    }
    perm <- idx[sample.int(length(idx))]
    n_te <- max(1L, as.integer(round(length(perm) * 0.15)))
    n_va <- max(1L, as.integer(round(length(perm) * 0.15)))
    splits[perm[seq_len(n_te)]] <- "test"
    splits[perm[(n_te + 1L):min(length(perm), n_te + n_va)]] <- "validation"
  }

  df$split <- splits
  return(df)
}

emotion_metrics_to_list <- function(m) {
  return(
    list(
      sample_count = m@sample_count,
      accuracy = round(m@accuracy, 4L),
      macro_f1 = round(m@macro_f1, 4L),
      per_emotion = lapply(
        m@per_emotion,
        function(pe) {
          return(
            list(
              support = pe$support,
              precision = round(pe$precision, 4L),
              recall = round(pe$recall, 4L),
              f1 = round(pe$f1, 4L)
            )
          )
        }
      )
    )
  )
}

fit_glmnet_emotion_baseline <- function(train_df, val_df, min_df = 2L, max_features = 12000L, seed = 42L) {
  class_labels <- review_emotion_labels()
  vocab <- build_review_tfidf_vocab(train_df$review_text, min_df = min_df, max_features = max_features)

  tr_trip <- encode_review_tfidf_triplets(train_df$review_text, vocab)
  x_tr <- Matrix::sparseMatrix(
    i = tr_trip$i,
    j = tr_trip$j,
    x = tr_trip$x,
    dims = c(tr_trip$nrow, tr_trip$ncol)
  )
  y_tr <- factor(train_df$emotion, levels = class_labels)

  va_trip <- encode_review_tfidf_triplets(val_df$review_text, vocab)
  x_va <- Matrix::sparseMatrix(
    i = va_trip$i,
    j = va_trip$j,
    x = va_trip$x,
    dims = c(va_trip$nrow, va_trip$ncol)
  )

  set.seed(as.integer(seed))
  fit <- glmnet::glmnet(
    x = x_tr,
    y = y_tr,
    family = "multinomial",
    alpha = 0.0,
    nlambda = 25L
  )

  best_lam <- fit$lambda[[length(fit$lambda)]]
  best_f1 <- -1.0
  for (lam in fit$lambda) {
    raw_p <- stats::predict(fit, newx = x_va, s = lam, type = "response")
    p_mat <- matrix(as.double(raw_p[, , 1L]), nrow = nrow(val_df), ncol = length(class_labels))
    m_va <- evaluate_emotion_predictions(val_df$emotion, p_mat, class_labels)
    if (m_va@macro_f1 > best_f1) {
      best_f1 <- m_va@macro_f1
      best_lam <- lam
    }
  }

  coef_list <- stats::coef(fit, s = best_lam)
  n_cls <- length(class_labels)
  n_feat <- length(vocab$terms)
  intercepts <- numeric(n_cls)
  w_mat <- matrix(0.0, nrow = n_cls, ncol = n_feat)

  for (c_idx in seq_len(n_cls)) {
    cls_name <- class_labels[[c_idx]]
    vec <- as.numeric(coef_list[[cls_name]])
    intercepts[[c_idx]] <- vec[[1L]]
    w_mat[c_idx, ] <- vec[-1L]
  }

  return(
    list(
      classes = class_labels,
      vocab = vocab,
      intercepts = intercepts,
      weight_matrix = w_mat,
      best_lambda = as.double(best_lam),
      val_macro_f1 = as.double(best_f1)
    )
  )
}

export_linear_emotion_json <- function(linear_model, out_path) {
  n_cls <- length(linear_model$classes)
  w_mat <- linear_model$weight_matrix
  weight_rows <- lapply(
    seq_len(n_cls),
    function(c_idx) {
      return(round(as.numeric(w_mat[c_idx, ]), 6L))
    }
  )

  payload <- list(
    format = "glmnet_linear_json",
    classes = linear_model$classes,
    terms = linear_model$vocab$terms,
    idf = round(as.numeric(linear_model$vocab$idf), 6L),
    intercepts = round(as.numeric(linear_model$intercepts), 6L),
    weights = weight_rows
  )
  jsonlite::write_json(payload, out_path, auto_unbox = TRUE)
  return(invisible(out_path))
}

predict_linear_batch <- function(texts, linear_model) {
  n <- length(texts)
  k <- length(linear_model$classes)
  out <- matrix(0.0, nrow = n, ncol = k)
  for (i in seq_len(n)) {
    out[i, ] <- predict_linear_emotion_probs(texts[[i]], linear_model)
  }
  return(out)
}

write_a4_parquet <- function(df, out_dir, name) {
  out_path <- file.path(out_dir, paste0(name, ".parquet"))
  if (requireNamespace("nanoparquet", quietly = TRUE)) {
    nanoparquet::write_parquet(df, out_path)
    return(out_path)
  }

  if (requireNamespace("arrow", quietly = TRUE)) {
    arrow::write_parquet(df, out_path)
    return(out_path)
  }

  stop("parquet export requires nanoparquet or arrow", call. = FALSE)
}

run_a4_training_pipeline <- function(
  raw_df,
  export_dir,
  indobert_dir = NULL,
  min_df = 2L,
  max_features = 12000L,
  bert_max_len = 128L,
  bert_batch_size = 16L,
  bert_epochs = 4L,
  bert_lr = 2e-5,
  seed = 42L,
  dataset_writer = write_a4_parquet
) {
  df <- prepare_prdect_dataframe(raw_df, seed = seed)
  tr_df <- df[df$split == "train", , drop = FALSE]
  va_df <- df[df$split == "validation", , drop = FALSE]
  te_df <- df[df$split == "test", , drop = FALSE]
  class_labels <- review_emotion_labels()

  log_a4_stage(
    sprintf(
      "PRDECT-ID deduplicated splits: total=%d train=%d val=%d test=%d",
      nrow(df),
      nrow(tr_df),
      nrow(va_df),
      nrow(te_df)
    )
  )

  base_dir <- file.path(export_dir, "a4_glmnet_baseline")
  bert_dir <- file.path(export_dir, "a4_indobert_model")
  ds_dir <- file.path(export_dir, "dataset")
  dir.create(base_dir, recursive = TRUE, showWarnings = FALSE)
  dir.create(bert_dir, recursive = TRUE, showWarnings = FALSE)
  dir.create(ds_dir, recursive = TRUE, showWarnings = FALSE)

  log_a4_stage("Training A4 TF-IDF + glmnet multinomial baseline")
  lin_model <- fit_glmnet_emotion_baseline(
    train_df = tr_df,
    val_df = va_df,
    min_df = min_df,
    max_features = max_features,
    seed = seed
  )
  export_linear_emotion_json(lin_model, file.path(base_dir, "glmnet_emotion.json"))

  va_base_probs <- predict_linear_batch(va_df$review_text, lin_model)
  te_base_probs <- predict_linear_batch(te_df$review_text, lin_model)
  base_val_m <- evaluate_emotion_predictions(va_df$emotion, va_base_probs, class_labels)
  base_test_m <- evaluate_emotion_predictions(te_df$emotion, te_base_probs, class_labels)

  trained_ts <- format(Sys.time(), tz = "UTC", format = "%Y-%m-%dT%H:%M:%SZ")
  jsonlite::write_json(
    list(
      model_id = "indonesian-review-emotion-glmnet",
      model_version = "1.0.0",
      format = "glmnet_linear_json",
      model_file = "glmnet_emotion.json",
      classes = class_labels,
      commit_sha = "0000000000000000000000000000000000000000",
      trained_at_utc = trained_ts,
      r_version = R.version.string
    ),
    file.path(base_dir, "manifest.json"),
    auto_unbox = TRUE,
    pretty = TRUE
  )

  indobert_report <- NULL
  promotion_passed <- FALSE

  if (!is.null(indobert_dir) && nzchar(indobert_dir) && dir.exists(indobert_dir)) {
    if (requireNamespace("cuda12.8", quietly = TRUE)) {
      loadNamespace("cuda12.8")
    }
    log_a4_stage("Fine-tuning pure-R torch IndoBERT on PRDECT-ID")
    cfg <- jsonlite::fromJSON(file.path(indobert_dir, "config.json"), simplifyVector = TRUE)
    vocab_tokens <- readLines(file.path(indobert_dir, "vocab.txt"), warn = FALSE, encoding = "UTF-8")
    wp_vocab <- build_wordpiece_vocab(vocab_tokens)

    weights_path <- file.path(indobert_dir, "model.safetensors")
    if (!file.exists(weights_path)) {
      weights_path <- file.path(indobert_dir, "pytorch_model.bin")
    }

    tr_y <- match(tr_df$emotion, class_labels)
    bert_fit <- train_indobert_emotion(
      train_texts = tr_df$review_text,
      train_y = tr_y,
      val_texts = va_df$review_text,
      val_emotions = va_df$emotion,
      cfg = cfg,
      wp_vocab = wp_vocab,
      pretrained_path = weights_path,
      class_labels = class_labels,
      max_len = bert_max_len,
      batch_size = bert_batch_size,
      epochs = bert_epochs,
      lr = bert_lr,
      seed = seed
    )

    va_enc <- encode_texts_wordpiece_matrix(va_df$review_text, wp_vocab, max_len = bert_max_len)
    te_enc <- encode_texts_wordpiece_matrix(te_df$review_text, wp_vocab, max_len = bert_max_len)
    va_bert_probs <- predict_indobert_probs(bert_fit$model, va_enc, batch_size = 32L, device = bert_fit$device)
    te_bert_probs <- predict_indobert_probs(bert_fit$model, te_enc, batch_size = 32L, device = bert_fit$device)

    bert_val_m <- evaluate_emotion_predictions(va_df$emotion, va_bert_probs, class_labels)
    bert_test_m <- evaluate_emotion_predictions(te_df$emotion, te_bert_probs, class_labels)
    promotion_passed <- passes_a4_promotion_gate(bert_test_m, base_test_m)

    save_indobert_safetensors(bert_fit$model, file.path(bert_dir, "model.safetensors"))
    file.copy(file.path(indobert_dir, "config.json"), file.path(bert_dir, "config.json"), overwrite = TRUE)
    file.copy(file.path(indobert_dir, "vocab.txt"), file.path(bert_dir, "vocab.txt"), overwrite = TRUE)

    jsonlite::write_json(
      list(
        model_id = "indonesian-review-emotion-indobert",
        model_version = "1.0.0",
        format = "indobert_safetensors",
        model_file = "model.safetensors",
        config_file = "config.json",
        vocab_file = "vocab.txt",
        max_len = as.integer(bert_max_len),
        classes = class_labels,
        base_checkpoint = "indobenchmark/indobert-base-p1",
        commit_sha = "0000000000000000000000000000000000000000",
        trained_at_utc = trained_ts,
        r_version = R.version.string
      ),
      file.path(bert_dir, "manifest.json"),
      auto_unbox = TRUE,
      pretty = TRUE
    )

    indobert_report <- list(
      device = bert_fit$device,
      loaded_tensors = bert_fit$loaded_tensors,
      max_len = as.integer(bert_max_len),
      epochs = as.integer(bert_epochs),
      history = bert_fit$history,
      validation = emotion_metrics_to_list(bert_val_m),
      test = emotion_metrics_to_list(bert_test_m)
    )
  }

  report <- list(
    a4_indobert_beats_baseline = promotion_passed,
    counts = list(
      total_dedup = nrow(df),
      train = nrow(tr_df),
      validation = nrow(va_df),
      test = nrow(te_df)
    ),
    glmnet_baseline = list(
      vocab_size = length(lin_model$vocab$terms),
      best_lambda = lin_model$best_lambda,
      validation = emotion_metrics_to_list(base_val_m),
      test = emotion_metrics_to_list(base_test_m)
    ),
    indobert_torch_gpu = indobert_report
  )

  jsonlite::write_json(report, file.path(base_dir, "eval_report.json"), auto_unbox = TRUE, pretty = TRUE)
  jsonlite::write_json(report, file.path(bert_dir, "eval_report.json"), auto_unbox = TRUE, pretty = TRUE)
  dataset_writer(df, ds_dir, "prdect_id_splits")

  log_a4_stage(sprintf("A4 pipeline complete: indobert_beats_baseline=%s", promotion_passed))
  return(report)
}

run_a4_kaggle_cli <- function(args) {
  if (length(args) < 4L) {
    stop("usage: Rscript train_a4_kaggle.R <repo_root> <prdect_csv> <indobert_dir> <export_dir>", call. = FALSE)
  }

  repo_root <- args[[1L]]
  csv_path <- args[[2L]]
  indobert_dir <- args[[3L]]
  export_dir <- args[[4L]]

  source(file.path(repo_root, "R", "bootstrap.R"), local = FALSE, encoding = "UTF-8")
  load_service_sources(repo_root)
  source(file.path(repo_root, "training", "a4_review_emotion", "indobert_torch.R"), local = FALSE, encoding = "UTF-8")

  raw_df <- utils::read.csv(csv_path, stringsAsFactors = FALSE, check.names = FALSE, encoding = "UTF-8")
  report <- run_a4_training_pipeline(
    raw_df = raw_df,
    export_dir = export_dir,
    indobert_dir = indobert_dir
  )

  cat(jsonlite::toJSON(report, auto_unbox = TRUE, pretty = TRUE), "\n")
  return(invisible(report))
}

if (sys.nframe() == 0L) {
  run_a4_kaggle_cli(commandArgs(trailingOnly = TRUE))
}
