review_emotion_labels <- function() {
  return(c("anger", "fear", "happy", "love", "sadness"))
}

emotion_to_sentiment <- function(emotion) {
  em <- tolower(trimws(as.character(emotion)))
  if (em %in% c("happy", "love")) {
    return("positive")
  }
  if (em %in% c("anger", "fear", "sadness")) {
    return("negative")
  }
  return("")
}

normalize_review_text <- function(text) {
  if (!is.character(text) || length(text) != 1L || is.na(text)) {
    return("")
  }

  s <- tolower(text)
  s <- gsub("https?://[^[:space:]]+", " ", s)
  s <- gsub("<[^>]+>", " ", s)
  s <- gsub("([a-z])\\1{2,}", "\\1\\1", s, perl = TRUE)
  s <- gsub("[^a-z0-9!? ]", " ", s)
  s <- gsub("[[:space:]]+", " ", trimws(s))
  return(s)
}

extract_review_ngrams <- function(text) {
  clean <- normalize_review_text(text)
  if (!nzchar(clean)) {
    return(character(0))
  }

  cues <- character(0)
  if (grepl("!", clean, fixed = TRUE)) {
    cues <- c(cues, "f:has_excl")
  }
  if (grepl("?", clean, fixed = TRUE)) {
    cues <- c(cues, "f:has_qmark")
  }

  word_str <- trimws(gsub("[[:space:]]+", " ", gsub("[!?]", " ", clean)))
  if (!nzchar(word_str)) {
    return(cues)
  }

  words <- strsplit(word_str, " ", fixed = TRUE)[[1L]]
  words <- words[nzchar(words)]
  if (length(words) == 0L) {
    return(cues)
  }

  words <- words[seq_len(min(length(words), 120L))]
  unigrams <- paste0("w:", words)

  bigrams <- character(0)
  if (length(words) >= 2L) {
    bigrams <- paste0("b:", words[seq_len(length(words) - 1L)], "_", words[2L:length(words)])
  }

  char_grams <- character(0)
  long_w <- words[nchar(words) >= 3L]
  if (length(long_w) > 0L) {
    long_w <- long_w[seq_len(min(length(long_w), 40L))]
    cg_list <- lapply(
      long_w,
      function(w) {
        padded <- paste0("^", w, "$")
        len <- nchar(padded)
        out <- character(0)
        if (len >= 3L) {
          s3 <- seq_len(len - 2L)
          out <- c(out, paste0("c3:", substr(rep(padded, length(s3)), s3, s3 + 2L)))
        }
        if (len >= 4L) {
          s4 <- seq_len(len - 3L)
          out <- c(out, paste0("c4:", substr(rep(padded, length(s4)), s4, s4 + 3L)))
        }
        return(out)
      }
    )
    char_grams <- unlist(cg_list, use.names = FALSE)
  }

  return(c(cues, unigrams, bigrams, char_grams))
}

build_review_tfidf_vocab <- function(texts, min_df = 2L, max_features = 12000L) {
  n_docs <- length(texts)
  if (n_docs == 0L) {
    stop("texts must be non-empty")
  }

  df_env <- new.env(hash = TRUE, parent = emptyenv())
  for (i in seq_len(n_docs)) {
    toks <- unique(extract_review_ngrams(texts[[i]]))
    for (tk in toks) {
      if (exists(tk, envir = df_env, inherits = FALSE)) {
        assign(tk, get(tk, envir = df_env, inherits = FALSE) + 1L, envir = df_env)
      } else {
        assign(tk, 1L, envir = df_env)
      }
    }
  }

  all_terms <- ls(df_env, all.names = TRUE)
  dfs <- vapply(all_terms, function(tk) get(tk, envir = df_env, inherits = FALSE), 0L)
  keep <- which(dfs >= as.integer(min_df))
  if (length(keep) == 0L) {
    keep <- seq_along(all_terms)
  }

  kept_terms <- all_terms[keep]
  kept_dfs <- dfs[keep]
  ord <- order(-kept_dfs, kept_terms)
  limit <- min(length(ord), as.integer(max_features))
  sel <- ord[seq_len(limit)]

  terms <- kept_terms[sel]
  term_dfs <- kept_dfs[sel]
  idf <- log((as.double(n_docs) + 1.0) / (as.double(term_dfs) + 1.0)) + 1.0

  idx_env <- new.env(hash = TRUE, parent = emptyenv())
  for (j in seq_along(terms)) {
    assign(terms[[j]], as.integer(j), envir = idx_env)
  }

  return(list(terms = terms, idf = idf, index = idx_env))
}

prepare_review_tfidf_index <- function(terms, idf) {
  idx_env <- new.env(hash = TRUE, parent = emptyenv())
  for (j in seq_along(terms)) {
    assign(terms[[j]], as.integer(j), envir = idx_env)
  }

  return(list(terms = as.character(terms), idf = as.double(idf), index = idx_env))
}

encode_review_tfidf_triplets <- function(texts, vocab) {
  n_docs <- length(texts)
  n_cols <- length(vocab$terms)
  if (n_docs == 0L || n_cols == 0L) {
    return(list(i = integer(0), j = integer(0), x = numeric(0), nrow = as.integer(n_docs), ncol = as.integer(n_cols)))
  }

  row_chunks <- vector("list", n_docs)
  col_chunks <- vector("list", n_docs)
  val_chunks <- vector("list", n_docs)
  idx_env <- vocab$index
  idf <- vocab$idf

  for (r in seq_len(n_docs)) {
    toks <- extract_review_ngrams(texts[[r]])
    if (length(toks) == 0L) {
      next
    }

    tab <- table(toks)
    tk_names <- names(tab)
    cols <- integer(0)
    vals <- numeric(0)
    for (k in seq_along(tk_names)) {
      tk <- tk_names[[k]]
      if (exists(tk, envir = idx_env, inherits = FALSE)) {
        col_id <- get(tk, envir = idx_env, inherits = FALSE)
        tf <- 1.0 + log(as.double(tab[[k]]))
        cols <- c(cols, col_id)
        vals <- c(vals, tf * idf[[col_id]])
      }
    }

    if (length(cols) > 0L) {
      l2 <- sqrt(sum(vals * vals))
      if (l2 > 0.0) {
        vals <- vals / l2
      }
      ord <- order(cols)
      row_chunks[[r]] <- rep(as.integer(r), length(cols))
      col_chunks[[r]] <- as.integer(cols[ord])
      val_chunks[[r]] <- as.double(vals[ord])
    }
  }

  return(
    list(
      i = unlist(row_chunks, use.names = FALSE),
      j = unlist(col_chunks, use.names = FALSE),
      x = unlist(val_chunks, use.names = FALSE),
      nrow = as.integer(n_docs),
      ncol = as.integer(n_cols)
    )
  )
}

predict_linear_emotion_probs <- function(text, linear_model) {
  classes <- as.character(linear_model$classes)
  logits <- as.double(linear_model$intercepts)

  tr <- encode_review_tfidf_triplets(c(as.character(text)), linear_model$vocab)
  if (length(tr$j) > 0L) {
    w_mat <- linear_model$weight_matrix
    for (k in seq_along(tr$j)) {
      logits <- logits + w_mat[, tr$j[[k]]] * tr$x[[k]]
    }
  }

  shifted <- logits - max(logits)
  exps <- exp(shifted)
  probs <- exps / sum(exps)
  names(probs) <- classes
  return(probs)
}
