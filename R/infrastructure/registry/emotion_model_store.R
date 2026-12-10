load_glmnet_emotion_slot <- function(slot_dir, manifest, desc) {
  model_path <- file.path(slot_dir, as.character(manifest$model_file))
  if (!file.exists(model_path) || grepl("\\.rds$", model_path, ignore.case = TRUE)) {
    stop(sprintf("invalid or missing glmnet emotion model file: %s", model_path), call. = FALSE)
  }

  raw_json <- jsonlite::fromJSON(model_path, simplifyVector = TRUE)
  if (!identical(as.character(raw_json$format), "glmnet_linear_json")) {
    stop(sprintf("unexpected emotion artifact format in %s", model_path), call. = FALSE)
  }

  classes <- as.character(raw_json$classes)
  terms <- as.character(raw_json$terms)
  idf <- as.double(raw_json$idf)
  intercepts <- as.double(raw_json$intercepts)
  vocab <- prepare_review_tfidf_index(terms, idf)
  w_mat <- if (is.matrix(raw_json$weights)) {
    matrix(as.double(raw_json$weights), nrow = length(classes), ncol = length(terms))
  } else {
    do.call(rbind, lapply(raw_json$weights, as.double))
  }
  linear_model <- list(
    classes = classes,
    vocab = vocab,
    intercepts = intercepts,
    weight_matrix = w_mat
  )

  return(
    list(
      is_ready = function() {
        return(TRUE)
      },
      descriptor = function() {
        return(desc)
      },
      classify_emotion = function(review_text) {
        return(predict_linear_emotion_probs(as.character(review_text), linear_model))
      }
    )
  )
}

load_indobert_emotion_slot <- function(slot_dir, manifest, desc) {
  if (!requireNamespace("torch", quietly = TRUE) || !requireNamespace("safetensors", quietly = TRUE)) {
    stop(
      "indobert_safetensors format requires the 'torch' and 'safetensors' R packages",
      call. = FALSE
    )
  }

  weights_path <- file.path(slot_dir, as.character(manifest$model_file))
  cfg_path <- file.path(slot_dir, as.character(manifest$config_file))
  vocab_path <- file.path(slot_dir, as.character(manifest$vocab_file))
  for (p in c(weights_path, cfg_path, vocab_path)) {
    if (!file.exists(p) || grepl("\\.rds$", p, ignore.case = TRUE)) {
      stop(sprintf("invalid or missing IndoBERT emotion model file: %s", p), call. = FALSE)
    }
  }

  if (!exists("create_indobert_classifier", mode = "function")) {
    helper_path <- file.path("training", "a4_review_emotion", "indobert_torch.R")
    if (!file.exists(helper_path)) {
      stop("IndoBERT pure-R torch runtime helper not found", call. = FALSE)
    }
    source(helper_path, local = FALSE, encoding = "UTF-8")
  }

  cfg <- jsonlite::fromJSON(cfg_path, simplifyVector = TRUE)
  vocab_lines <- readLines(vocab_path, warn = FALSE, encoding = "UTF-8")
  vocab <- build_wordpiece_vocab(vocab_lines)
  classes <- as.character(manifest$classes)
  max_len <- as.integer(manifest$max_len)
  device <- if (isTRUE(torch::cuda_is_available())) "cuda" else "cpu"
  model <- create_indobert_classifier(cfg, num_labels = length(classes))
  load_pretrained_indobert(model, weights_path)
  model$to(device = device)
  model$eval()

  return(
    list(
      is_ready = function() {
        return(TRUE)
      },
      descriptor = function() {
        return(desc)
      },
      classify_emotion = function(review_text) {
        encoded <- encode_texts_wordpiece_matrix(
          texts = c(as.character(review_text)),
          wp_vocab = vocab,
          max_len = max_len
        )
        prob_mat <- predict_indobert_probs(
          model = model,
          encoded = encoded,
          batch_size = 1L,
          device = device
        )
        row_probs <- as.double(prob_mat[1L, ])
        names(row_probs) <- classes
        return(row_probs)
      }
    )
  )
}

load_emotion_model_slot <- function(model_dir, alias_name = "live") {
  bad_rds <- scan_forbidden_rds_files(model_dir)
  if (length(bad_rds) > 0L) {
    stop("forbidden .rds artefact detected in model directory", call. = FALSE)
  }

  slot_dir <- file.path(model_dir, "review_emotion", alias_name)
  manifest_path <- file.path(slot_dir, "manifest.json")
  if (!file.exists(manifest_path)) {
    return(new_unavailable_emotion_port())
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

  if (identical(desc@format, "glmnet_linear_json")) {
    return(load_glmnet_emotion_slot(slot_dir, manifest, desc))
  }

  if (identical(desc@format, "indobert_safetensors")) {
    return(load_indobert_emotion_slot(slot_dir, manifest, desc))
  }

  stop(sprintf("unsupported review_emotion model format: %s", desc@format), call. = FALSE)
}
