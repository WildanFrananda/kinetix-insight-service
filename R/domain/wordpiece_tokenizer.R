build_wordpiece_vocab <- function(vocab_tokens) {
  toks <- as.character(vocab_tokens)
  if (length(toks) == 0L) {
    stop("vocab_tokens must be non-empty")
  }

  id_env <- new.env(hash = TRUE, parent = emptyenv())
  for (i in seq_along(toks)) {
    assign(toks[[i]], as.integer(i - 1L), envir = id_env)
  }

  lookup_special <- function(tok, fallback) {
    if (exists(tok, envir = id_env, inherits = FALSE)) {
      return(get(tok, envir = id_env, inherits = FALSE))
    }
    return(as.integer(fallback))
  }

  return(
    list(
      index = id_env,
      size = as.integer(length(toks)),
      pad_id = lookup_special("[PAD]", 0L),
      unk_id = lookup_special("[UNK]", 1L),
      cls_id = lookup_special("[CLS]", 2L),
      sep_id = lookup_special("[SEP]", 3L)
    )
  )
}

basic_bert_tokenize <- function(text) {
  if (!is.character(text) || length(text) != 1L || is.na(text)) {
    return(character(0))
  }

  s <- tolower(text)
  s <- gsub("([[:punct:]])", " \\1 ", s)
  s <- gsub("[[:space:]]+", " ", trimws(s))
  if (!nzchar(s)) {
    return(character(0))
  }

  parts <- strsplit(s, " ", fixed = TRUE)[[1L]]
  return(parts[nzchar(parts)])
}

wordpiece_split_word <- function(word, wp_vocab, max_word_chars = 100L) {
  n_chars <- nchar(word)
  if (n_chars == 0L) {
    return(integer(0))
  }

  if (n_chars > as.integer(max_word_chars)) {
    return(wp_vocab$unk_id)
  }

  id_env <- wp_vocab$index
  if (exists(word, envir = id_env, inherits = FALSE)) {
    return(get(word, envir = id_env, inherits = FALSE))
  }

  ids <- integer(0)
  start <- 1L
  while (start <= n_chars) {
    end <- n_chars
    found_id <- NA_integer_
    while (start <= end) {
      piece <- substr(word, start, end)
      cand <- if (start > 1L) paste0("##", piece) else piece
      if (exists(cand, envir = id_env, inherits = FALSE)) {
        found_id <- get(cand, envir = id_env, inherits = FALSE)
        break
      }
      end <- end - 1L
    }

    if (is.na(found_id)) {
      return(wp_vocab$unk_id)
    }

    ids <- c(ids, found_id)
    start <- end + 1L
  }

  return(ids)
}

tokenize_wordpiece_ids <- function(text, wp_vocab, max_len = 128L) {
  limit <- max(4L, as.integer(max_len))
  words <- basic_bert_tokenize(text)
  body_ids <- integer(0)
  max_body <- limit - 2L

  for (w in words) {
    piece_ids <- wordpiece_split_word(w, wp_vocab)
    if (length(body_ids) + length(piece_ids) > max_body) {
      rem <- max_body - length(body_ids)
      if (rem > 0L) {
        body_ids <- c(body_ids, piece_ids[seq_len(rem)])
      }
      break
    }
    body_ids <- c(body_ids, piece_ids)
  }

  seq_ids <- c(wp_vocab$cls_id, body_ids, wp_vocab$sep_id)
  seq_len_real <- length(seq_ids)
  pad_len <- limit - seq_len_real

  input_ids <- if (pad_len > 0L) c(seq_ids, rep(wp_vocab$pad_id, pad_len)) else seq_ids
  attn_mask <- if (pad_len > 0L) c(rep(1L, seq_len_real), rep(0L, pad_len)) else rep(1L, limit)
  type_ids <- rep(0L, limit)

  return(
    list(
      input_ids = as.integer(input_ids),
      attention_mask = as.integer(attn_mask),
      token_type_ids = as.integer(type_ids),
      token_count = as.integer(seq_len_real)
    )
  )
}
