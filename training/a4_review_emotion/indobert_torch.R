bert_embeddings_module <- function(cfg) {
  return(
    torch::nn_module(
      "BertEmbeddings",
      initialize = function() {
        self$word_embeddings <- torch::nn_embedding(
          num_embeddings = as.integer(cfg$vocab_size),
          embedding_dim = as.integer(cfg$hidden_size),
          padding_idx = as.integer(cfg$pad_token_id) + 1L
        )
        self$position_embeddings <- torch::nn_embedding(
          num_embeddings = as.integer(cfg$max_position_embeddings),
          embedding_dim = as.integer(cfg$hidden_size)
        )
        self$token_type_embeddings <- torch::nn_embedding(
          num_embeddings = as.integer(cfg$type_vocab_size),
          embedding_dim = as.integer(cfg$hidden_size)
        )
        self$layer_norm <- torch::nn_layer_norm(
          normalized_shape = as.integer(cfg$hidden_size),
          eps = as.double(cfg$layer_norm_eps)
        )
        self$dropout <- torch::nn_dropout(p = as.double(cfg$hidden_dropout_prob))
        return(invisible(NULL))
      },
      forward = function(input_ids, token_type_ids) {
        seq_len <- input_ids$size(2L)
        pos_ids <- torch::torch_arange(
          start = 1L,
          end = seq_len,
          dtype = torch::torch_long(),
          device = input_ids$device
        )$unsqueeze(1L)$expand_as(input_ids)

        w_emb <- self$word_embeddings(input_ids + 1L)
        p_emb <- self$position_embeddings(pos_ids)
        t_emb <- self$token_type_embeddings(token_type_ids + 1L)
        out <- self$layer_norm(w_emb + p_emb + t_emb)
        return(self$dropout(out))
      }
    )()
  )
}

bert_self_attention_module <- function(cfg) {
  n_heads <- as.integer(cfg$num_attention_heads)
  h_size <- as.integer(cfg$hidden_size)
  head_dim <- as.integer(h_size %/% n_heads)
  scale_val <- sqrt(as.double(head_dim))

  return(
    torch::nn_module(
      "BertSelfAttention",
      initialize = function() {
        self$num_heads <- n_heads
        self$head_dim <- head_dim
        self$all_head_size <- h_size
        self$scale_val <- scale_val
        self$query <- torch::nn_linear(h_size, h_size)
        self$key <- torch::nn_linear(h_size, h_size)
        self$value <- torch::nn_linear(h_size, h_size)
        self$dropout <- torch::nn_dropout(p = as.double(cfg$attention_probs_dropout_prob))
        return(invisible(NULL))
      },
      transpose_scores = function(x) {
        bsz <- x$size(1L)
        slen <- x$size(2L)
        return(x$view(c(bsz, slen, self$num_heads, self$head_dim))$permute(c(1L, 3L, 2L, 4L)))
      },
      forward = function(hidden_states, ext_mask) {
        q <- self$transpose_scores(self$query(hidden_states))
        k <- self$transpose_scores(self$key(hidden_states))
        v <- self$transpose_scores(self$value(hidden_states))

        scores <- torch::torch_matmul(q, k$transpose(-1L, -2L)) / self$scale_val
        scores <- scores + ext_mask
        probs <- self$dropout(torch::nnf_softmax(scores, dim = -1L))

        ctx <- torch::torch_matmul(probs, v)$permute(c(1L, 3L, 2L, 4L))$contiguous()
        return(ctx$view(c(hidden_states$size(1L), hidden_states$size(2L), self$all_head_size)))
      }
    )()
  )
}

bert_self_output_module <- function(cfg) {
  h_size <- as.integer(cfg$hidden_size)
  return(
    torch::nn_module(
      "BertSelfOutput",
      initialize = function() {
        self$dense <- torch::nn_linear(h_size, h_size)
        self$layer_norm <- torch::nn_layer_norm(h_size, eps = as.double(cfg$layer_norm_eps))
        self$dropout <- torch::nn_dropout(p = as.double(cfg$hidden_dropout_prob))
        return(invisible(NULL))
      },
      forward = function(hidden_states, input_tensor) {
        x <- self$dropout(self$dense(hidden_states))
        return(self$layer_norm(x + input_tensor))
      }
    )()
  )
}

bert_attention_module <- function(cfg) {
  return(
    torch::nn_module(
      "BertAttention",
      initialize = function() {
        self$self <- bert_self_attention_module(cfg)
        self$output <- bert_self_output_module(cfg)
        return(invisible(NULL))
      },
      forward = function(hidden_states, ext_mask) {
        self_out <- self$self(hidden_states, ext_mask)
        return(self$output(self_out, hidden_states))
      }
    )()
  )
}

bert_intermediate_module <- function(cfg) {
  return(
    torch::nn_module(
      "BertIntermediate",
      initialize = function() {
        self$dense <- torch::nn_linear(
          as.integer(cfg$hidden_size),
          as.integer(cfg$intermediate_size)
        )
        return(invisible(NULL))
      },
      forward = function(hidden_states) {
        return(torch::nnf_gelu(self$dense(hidden_states)))
      }
    )()
  )
}

bert_output_module <- function(cfg) {
  h_size <- as.integer(cfg$hidden_size)
  return(
    torch::nn_module(
      "BertOutput",
      initialize = function() {
        self$dense <- torch::nn_linear(as.integer(cfg$intermediate_size), h_size)
        self$layer_norm <- torch::nn_layer_norm(h_size, eps = as.double(cfg$layer_norm_eps))
        self$dropout <- torch::nn_dropout(p = as.double(cfg$hidden_dropout_prob))
        return(invisible(NULL))
      },
      forward = function(hidden_states, input_tensor) {
        x <- self$dropout(self$dense(hidden_states))
        return(self$layer_norm(x + input_tensor))
      }
    )()
  )
}

bert_layer_module <- function(cfg) {
  return(
    torch::nn_module(
      "BertLayer",
      initialize = function() {
        self$attention <- bert_attention_module(cfg)
        self$intermediate <- bert_intermediate_module(cfg)
        self$output <- bert_output_module(cfg)
        return(invisible(NULL))
      },
      forward = function(hidden_states, ext_mask) {
        attn_out <- self$attention(hidden_states, ext_mask)
        inter_out <- self$intermediate(attn_out)
        return(self$output(inter_out, attn_out))
      }
    )()
  )
}

bert_encoder_module <- function(cfg) {
  n_layers <- as.integer(cfg$num_hidden_layers)
  return(
    torch::nn_module(
      "BertEncoder",
      initialize = function() {
        layers <- lapply(seq_len(n_layers), function(i) {
          return(bert_layer_module(cfg))
        })
        self$layer <- torch::nn_module_list(layers)
        return(invisible(NULL))
      },
      forward = function(hidden_states, ext_mask) {
        x <- hidden_states
        for (i in seq_along(self$layer)) {
          x <- self$layer[[i]](x, ext_mask)
        }
        return(x)
      }
    )()
  )
}

bert_pooler_module <- function(cfg) {
  h_size <- as.integer(cfg$hidden_size)
  return(
    torch::nn_module(
      "BertPooler",
      initialize = function() {
        self$dense <- torch::nn_linear(h_size, h_size)
        return(invisible(NULL))
      },
      forward = function(hidden_states) {
        first_tok <- hidden_states[, 1L, ]
        return(torch::torch_tanh(self$dense(first_tok)))
      }
    )()
  )
}

bert_backbone_module <- function(cfg) {
  return(
    torch::nn_module(
      "BertModel",
      initialize = function() {
        self$embeddings <- bert_embeddings_module(cfg)
        self$encoder <- bert_encoder_module(cfg)
        self$pooler <- bert_pooler_module(cfg)
        return(invisible(NULL))
      },
      forward = function(input_ids, attention_mask, token_type_ids) {
        ext_mask <- (1.0 - attention_mask$to(dtype = torch::torch_float()))$unsqueeze(2L)$unsqueeze(3L) * -10000.0
        emb <- self$embeddings(input_ids, token_type_ids)
        seq_out <- self$encoder(emb, ext_mask)
        return(self$pooler(seq_out))
      }
    )()
  )
}

create_indobert_classifier <- function(cfg, num_labels = 5L) {
  return(
    torch::nn_module(
      "IndoBertForSequenceClassification",
      initialize = function() {
        self$bert <- bert_backbone_module(cfg)
        self$dropout <- torch::nn_dropout(p = as.double(cfg$hidden_dropout_prob))
        self$classifier <- torch::nn_linear(as.integer(cfg$hidden_size), as.integer(num_labels))
        return(invisible(NULL))
      },
      forward = function(input_ids, attention_mask, token_type_ids) {
        pooled <- self$bert(input_ids, attention_mask, token_type_ids)
        return(self$classifier(self$dropout(pooled)))
      }
    )()
  )
}

normalize_bert_state_keys <- function(raw_keys, target_keys) {
  has_layer_12 <- any(grepl("^bert\\.encoder\\.layer\\.12\\.", target_keys))
  has_layer_0 <- any(grepl("^bert\\.encoder\\.layer\\.0\\.", target_keys))
  has_layer_1 <- any(grepl("^bert\\.encoder\\.layer\\.1\\.", target_keys))
  uses_one_based <- has_layer_12 || (!has_layer_0 && has_layer_1)
  src_is_zero_based <- any(grepl("encoder\\.layer\\.0\\.", raw_keys))

  mapped <- character(length(raw_keys))
  for (i in seq_along(raw_keys)) {
    k <- raw_keys[[i]]
    k <- sub("LayerNorm\\.gamma$", "layer_norm.weight", k)
    k <- sub("LayerNorm\\.beta$", "layer_norm.bias", k)
    k <- sub("LayerNorm\\.weight$", "layer_norm.weight", k)
    k <- sub("LayerNorm\\.bias$", "layer_norm.bias", k)
    if (!startsWith(k, "bert.") && !startsWith(k, "classifier.")) {
      k <- paste0("bert.", k)
    }
    if (uses_one_based && src_is_zero_based && grepl("^bert\\.encoder\\.layer\\.[0-9]+\\.", k)) {
      m <- regexec("^bert\\.encoder\\.layer\\.([0-9]+)\\.(.*)$", k)
      parts <- regmatches(k, m)[[1L]]
      if (length(parts) == 3L) {
        k <- sprintf("bert.encoder.layer.%d.%s", as.integer(parts[[2L]]) + 1L, parts[[3L]])
      }
    }
    mapped[[i]] <- k
  }

  return(mapped)
}

load_pretrained_indobert <- function(model, weights_path) {
  if (!file.exists(weights_path)) {
    stop(sprintf("IndoBERT weights file not found: %s", weights_path), call. = FALSE)
  }

  raw_sd <- if (grepl("\\.safetensors$", weights_path, ignore.case = TRUE)) {
    safetensors::safe_load_file(weights_path, framework = "torch")
  } else {
    torch::load_state_dict(weights_path)
  }

  target_sd <- model$state_dict()
  target_keys <- names(target_sd)
  mapped_keys <- normalize_bert_state_keys(names(raw_sd), target_keys)

  src_by_target <- list()
  for (i in seq_along(mapped_keys)) {
    mk <- mapped_keys[[i]]
    if (mk %in% target_keys) {
      src_by_target[[mk]] <- raw_sd[[i]]
    }
  }

  required_bert_keys <- target_keys[startsWith(target_keys, "bert.")]
  missing_keys <- setdiff(required_bert_keys, names(src_by_target))
  if (length(missing_keys) > 0L) {
    stop(
      sprintf(
        "failed to map %d IndoBERT encoder weights (first missing: %s)",
        length(missing_keys),
        missing_keys[[1L]]
      ),
      call. = FALSE
    )
  }

  torch::with_no_grad({
    for (tk in names(src_by_target)) {
      src_t <- src_by_target[[tk]]
      dst_t <- target_sd[[tk]]
      if (!identical(as.integer(src_t$size()), as.integer(dst_t$size()))) {
        stop(sprintf("tensor shape mismatch for %s", tk), call. = FALSE)
      }
      dst_t$copy_(src_t$to(dtype = dst_t$dtype, device = dst_t$device))
    }
  })

  return(invisible(length(src_by_target)))
}

save_indobert_safetensors <- function(model, out_path) {
  sd <- lapply(
    model$state_dict(),
    function(t) {
      return(t$detach()$to(device = "cpu")$contiguous())
    }
  )
  safetensors::safe_save_file(sd, out_path)
  return(invisible(out_path))
}

encode_texts_wordpiece_matrix <- function(texts, wp_vocab, max_len = 128L) {
  n <- length(texts)
  ids <- matrix(wp_vocab$pad_id, nrow = n, ncol = as.integer(max_len))
  masks <- matrix(0L, nrow = n, ncol = as.integer(max_len))
  types <- matrix(0L, nrow = n, ncol = as.integer(max_len))

  for (i in seq_len(n)) {
    enc <- tokenize_wordpiece_ids(texts[[i]], wp_vocab, max_len = max_len)
    ids[i, ] <- enc$input_ids
    masks[i, ] <- enc$attention_mask
    types[i, ] <- enc$token_type_ids
  }

  return(list(input_ids = ids, attention_mask = masks, token_type_ids = types))
}

predict_indobert_probs <- function(model, encoded, batch_size = 32L, device = "cpu") {
  model$eval()
  n <- nrow(encoded$input_ids)
  out_chunks <- list()
  dev <- torch::torch_device(device)

  torch::with_no_grad({
    starts <- seq.int(1L, n, by = as.integer(batch_size))
    for (s in starts) {
      e <- min(n, s + as.integer(batch_size) - 1L)
      idx <- s:e
      t_ids <- torch::torch_tensor(
        encoded$input_ids[idx, , drop = FALSE],
        dtype = torch::torch_long(),
        device = dev
      )
      t_msk <- torch::torch_tensor(
        encoded$attention_mask[idx, , drop = FALSE],
        dtype = torch::torch_long(),
        device = dev
      )
      t_typ <- torch::torch_tensor(
        encoded$token_type_ids[idx, , drop = FALSE],
        dtype = torch::torch_long(),
        device = dev
      )
      logits <- model(t_ids, t_msk, t_typ)
      probs <- torch::nnf_softmax(logits, dim = 2L)$to(device = "cpu")
      out_chunks[[length(out_chunks) + 1L]] <- torch::as_array(probs)
    }
  })

  return(do.call(rbind, out_chunks))
}

train_indobert_emotion <- function(
  train_texts,
  train_y,
  val_texts,
  val_emotions,
  cfg,
  wp_vocab,
  pretrained_path,
  class_labels = review_emotion_labels(),
  max_len = 128L,
  batch_size = 16L,
  epochs = 4L,
  lr = 2e-5,
  seed = 42L
) {
  dev_name <- if (torch::cuda_is_available()) "cuda" else "cpu"
  dev <- torch::torch_device(dev_name)
  torch::torch_manual_seed(as.integer(seed))

  model <- create_indobert_classifier(cfg, num_labels = length(class_labels))
  n_loaded <- load_pretrained_indobert(model, pretrained_path)
  model$to(device = dev)

  tr_enc <- encode_texts_wordpiece_matrix(train_texts, wp_vocab, max_len = max_len)
  va_enc <- encode_texts_wordpiece_matrix(val_texts, wp_vocab, max_len = max_len)

  opt <- torch::optim_adamw(model$parameters, lr = as.double(lr), weight_decay = 0.01)
  n_train <- length(train_texts)
  steps_per_epoch <- as.integer(ceiling(n_train / as.double(batch_size)))
  total_steps <- max(1L, steps_per_epoch * as.integer(epochs))
  warmup_steps <- max(1L, as.integer(floor(total_steps * 0.1)))

  best_f1 <- -1.0
  best_sd <- NULL
  history <- list()
  global_step <- 0L
  set.seed(as.integer(seed))

  for (ep in seq_len(as.integer(epochs))) {
    model$train()
    perm <- sample.int(n_train)
    ep_losses <- numeric(0)

    starts <- seq.int(1L, n_train, by = as.integer(batch_size))
    for (s in starts) {
      e <- min(n_train, s + as.integer(batch_size) - 1L)
      idx <- perm[s:e]
      global_step <- global_step + 1L

      lr_mult <- if (global_step <= warmup_steps) {
        as.double(global_step) / as.double(warmup_steps)
      } else {
        max(0.05, as.double(total_steps - global_step) / as.double(max(1L, total_steps - warmup_steps)))
      }
      opt$param_groups[[1L]]$lr <- as.double(lr) * lr_mult

      t_ids <- torch::torch_tensor(
        tr_enc$input_ids[idx, , drop = FALSE],
        dtype = torch::torch_long(),
        device = dev
      )
      t_msk <- torch::torch_tensor(
        tr_enc$attention_mask[idx, , drop = FALSE],
        dtype = torch::torch_long(),
        device = dev
      )
      t_typ <- torch::torch_tensor(
        tr_enc$token_type_ids[idx, , drop = FALSE],
        dtype = torch::torch_long(),
        device = dev
      )
      t_y <- torch::torch_tensor(as.integer(train_y[idx]), dtype = torch::torch_long(), device = dev)

      opt$zero_grad()
      logits <- model(t_ids, t_msk, t_typ)
      loss <- torch::nnf_cross_entropy(logits, t_y)
      loss$backward()
      torch::nn_utils_clip_grad_norm_(model$parameters, max_norm = 1.0)
      opt$step()

      ep_losses <- c(ep_losses, as.numeric(loss$item()))
    }

    va_probs <- predict_indobert_probs(model, va_enc, batch_size = max(16L, as.integer(batch_size)), device = dev_name)
    va_m <- evaluate_emotion_predictions(val_emotions, va_probs, class_labels)
    history[[ep]] <- list(
      epoch = ep,
      train_loss = round(mean(ep_losses), 4L),
      val_accuracy = round(va_m@accuracy, 4L),
      val_macro_f1 = round(va_m@macro_f1, 4L)
    )
    cat(
      sprintf(
        "[IndoBERT epoch %d/%d] device=%s loss=%.4f val_acc=%.4f val_macro_f1=%.4f\n",
        ep,
        as.integer(epochs),
        dev_name,
        mean(ep_losses),
        va_m@accuracy,
        va_m@macro_f1
      )
    )
    utils::flush.console()

    if (va_m@macro_f1 > best_f1) {
      best_f1 <- va_m@macro_f1
      best_sd <- lapply(model$state_dict(), function(t) {
        return(t$detach()$to(device = "cpu")$clone())
      })
    }
  }

  if (!is.null(best_sd)) {
    torch::with_no_grad({
      cur_sd <- model$state_dict()
      for (nm in names(best_sd)) {
        cur_sd[[nm]]$copy_(best_sd[[nm]]$to(device = dev))
      }
    })
  }

  return(
    list(
      model = model,
      device = dev_name,
      loaded_tensors = n_loaded,
      best_val_macro_f1 = best_f1,
      history = history
    )
  )
}
