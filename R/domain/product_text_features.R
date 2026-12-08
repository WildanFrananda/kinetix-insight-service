normalize_product_text <- function(text) {
  if (!is.character(text) || length(text) != 1L || is.na(text)) {
    return("")
  }

  s <- tolower(text)
  s <- gsub("<[^>]+>", " ", s)
  s <- gsub("[^a-z0-9.,/ -]", " ", s)
  s <- gsub("[[:space:]]+", " ", trimws(s))
  return(s)
}

extract_numeric_match <- function(text, pattern) {
  m <- regexec(pattern, text, perl = TRUE)
  hits <- regmatches(text, m)[[1L]]
  if (length(hits) < 2L) {
    return(NA_real_)
  }

  raw_num <- gsub(",", ".", hits[[2L]], fixed = TRUE)
  val <- suppressWarnings(as.double(raw_num))
  if (is.na(val) || !is.finite(val) || val <= 0.0) {
    return(NA_real_)
  }

  return(val)
}

extract_quantity_cues <- function(text) {
  s <- normalize_product_text(text)
  if (!nzchar(s)) {
    return(
      list(
        weight_grams = 0.0,
        volume_ml = 0.0,
        pack_count = 1.0
      )
    )
  }

  s <- gsub("([0-9])x([0-9])", "\\1 x \\2", s)

  pack_count <- 1.0
  pack_patterns <- c(
    "(?:pack\\s+of|set\\s+of|box\\s+of|isi|paket)\\s*([0-9]+)",
    "([0-9]+)\\s*(?:-|\\s)?(?:pack|packs|pcs|buah|biji|sachet|bungkus|botol|kaleng|ct|count)\\b",
    "\\b([0-9]+)\\s*x\\s*[0-9]"
  )
  for (pat in pack_patterns) {
    pk <- extract_numeric_match(s, pat)
    if (!is.na(pk) && pk >= 1.0 && pk <= 500.0) {
      pack_count <- pk
      break
    }
  }

  weight_grams <- 0.0
  kg_val <- extract_numeric_match(s, "(?:^|[^a-z0-9])([0-9]+(?:[.,][0-9]+)?)\\s*(?:kg|kgs|kilogram|kilograms)\\b")
  g_val <- extract_numeric_match(s, "(?:^|[^a-z0-9])([0-9]+(?:[.,][0-9]+)?)\\s*(?:g|gr|grm|gram|grams)\\b")
  mg_val <- extract_numeric_match(s, "(?:^|[^a-z0-9])([0-9]+(?:[.,][0-9]+)?)\\s*(?:mg|milligram|milligrams)\\b")
  lb_val <- extract_numeric_match(s, "(?:^|[^a-z0-9])([0-9]+(?:[.,][0-9]+)?)\\s*(?:lb|lbs|pound|pounds)\\b")
  oz_val <- extract_numeric_match(s, "(?:^|[^a-z0-9])([0-9]+(?:[.,][0-9]+)?)\\s*(?:oz|ounce|ounces)\\b")

  if (!is.na(kg_val)) {
    weight_grams <- kg_val * 1000.0
  } else if (!is.na(g_val)) {
    weight_grams <- g_val
  } else if (!is.na(lb_val)) {
    weight_grams <- lb_val * 453.59237
  } else if (!is.na(oz_val) && !grepl("fl\\.?\\s*oz", s)) {
    weight_grams <- oz_val * 28.349523
  } else if (!is.na(mg_val)) {
    weight_grams <- mg_val / 1000.0
  }

  volume_ml <- 0.0
  l_pat <- "(?:^|[^a-z0-9])([0-9]+(?:[.,][0-9]+)?)\\s*(?:l|lt|ltr|liter|litre|liters|litres)\\b"
  l_val <- extract_numeric_match(s, l_pat)
  ml_val <- extract_numeric_match(s, "(?:^|[^a-z0-9])([0-9]+(?:[.,][0-9]+)?)\\s*(?:ml|milliliter|millilitre)\\b")
  floz_val <- extract_numeric_match(s, "(?:^|[^a-z0-9])([0-9]+(?:[.,][0-9]+)?)\\s*(?:fl\\.?\\s*oz)\\b")

  if (!is.na(l_val)) {
    volume_ml <- l_val * 1000.0
  } else if (!is.na(ml_val)) {
    volume_ml <- ml_val
  } else if (!is.na(floz_val)) {
    volume_ml <- floz_val * 29.57353
  }

  if (pack_count > 1.0 && grepl("\\b[0-9]+\\s*x\\s*[0-9]", s)) {
    weight_grams <- weight_grams * pack_count
    volume_ml <- volume_ml * pack_count
  }

  return(
    list(
      weight_grams = min(1000000.0, max(0.0, weight_grams)),
      volume_ml = min(1000000.0, max(0.0, volume_ml)),
      pack_count = pack_count
    )
  )
}

hash_token_bucket <- function(token, n_buckets) {
  bytes <- utf8ToInt(token)
  if (length(bytes) == 0L) {
    return(1L)
  }

  acc <- 2166136261.0
  mod_val <- 2147483647.0
  for (b in bytes) {
    acc <- (acc * 16777619.0 + as.double(b)) %% mod_val
  }

  return(as.integer(floor(acc) %% as.integer(n_buckets)) + 1L)
}

extract_product_ngrams <- function(text) {
  clean <- normalize_product_text(text)
  if (!nzchar(clean)) {
    return(character(0))
  }

  word_text <- gsub("[^a-z0-9 ]", " ", clean)
  words <- strsplit(trimws(gsub("[[:space:]]+", " ", word_text)), " ", fixed = TRUE)[[1L]]
  words <- words[nchar(words) >= 2L]
  if (length(words) == 0L) {
    return(character(0))
  }

  words <- words[seq_len(min(length(words), 48L))]
  unigrams <- paste0("w:", words)

  bigrams <- character(0)
  if (length(words) >= 2L) {
    bigrams <- paste0("b:", words[seq_len(length(words) - 1L)], "_", words[2L:length(words)])
  }

  char_grams <- character(0)
  long_words <- words[nchar(words) >= 4L]
  if (length(long_words) > 0L) {
    long_words <- long_words[seq_len(min(length(long_words), 12L))]
    cg_list <- lapply(
      long_words,
      function(w) {
        len <- nchar(w)
        starts <- seq_len(min(len - 3L, 6L))
        return(paste0("c:", substr(rep(w, length(starts)), starts, starts + 3L)))
      }
    )
    char_grams <- unlist(cg_list, use.names = FALSE)
  }

  return(unique(c(unigrams, bigrams, char_grams)))
}

product_dense_feature_names <- function() {
  return(
    c(
      "log_explicit_weight",
      "has_explicit_weight",
      "log_explicit_volume",
      "has_explicit_volume",
      "log_effective_grams",
      "log_pack_count",
      "title_char_len",
      "title_word_count",
      "has_dimensions",
      "log_volume_cm3",
      "log_max_dim_mm",
      "category_class_id"
    )
  )
}

build_product_dense_matrix <- function(
  titles,
  descriptions = rep("", length(titles)),
  category_slugs = rep("", length(titles)),
  length_mm = rep(0.0, length(titles)),
  width_mm = rep(0.0, length(titles)),
  height_mm = rep(0.0, length(titles))
) {
  n <- length(titles)
  cols <- product_dense_feature_names()
  mat <- matrix(0.0, nrow = n, ncol = length(cols))
  colnames(mat) <- cols

  for (i in seq_len(n)) {
    t_str <- if (is.na(titles[[i]])) "" else as.character(titles[[i]])
    d_str <- if (is.na(descriptions[[i]])) "" else as.character(descriptions[[i]])
    combined <- paste(t_str, d_str)
    cues <- extract_quantity_cues(combined)
    eff_g <- if (cues$weight_grams > 0.0) cues$weight_grams else cues$volume_ml

    norm_title <- normalize_product_text(t_str)
    w_cnt <- if (nzchar(norm_title)) length(strsplit(norm_title, " ", fixed = TRUE)[[1L]]) else 0L

    l_mm <- max(0.0, as.double(if (is.na(length_mm[[i]])) 0.0 else length_mm[[i]]))
    w_mm <- max(0.0, as.double(if (is.na(width_mm[[i]])) 0.0 else width_mm[[i]]))
    h_mm <- max(0.0, as.double(if (is.na(height_mm[[i]])) 0.0 else height_mm[[i]]))
    has_dim <- if (l_mm > 0.0 && w_mm > 0.0 && h_mm > 0.0) 1.0 else 0.0
    vol_cm3 <- if (has_dim > 0.0) (l_mm * w_mm * h_mm) / 1000.0 else 0.0
    max_dim <- max(l_mm, w_mm, h_mm)

    mat[i, 1L] <- log1p(cues$weight_grams)
    mat[i, 2L] <- if (cues$weight_grams > 0.0) 1.0 else 0.0
    mat[i, 3L] <- log1p(cues$volume_ml)
    mat[i, 4L] <- if (cues$volume_ml > 0.0) 1.0 else 0.0
    mat[i, 5L] <- log1p(eff_g)
    mat[i, 6L] <- log1p(cues$pack_count)
    mat[i, 7L] <- as.double(nchar(norm_title))
    mat[i, 8L] <- as.double(w_cnt)
    mat[i, 9L] <- has_dim
    mat[i, 10L] <- log1p(vol_cm3)
    mat[i, 11L] <- log1p(max_dim)
    mat[i, 12L] <- as.double(category_slug_to_id(category_slugs[[i]]))
  }

  return(mat)
}

build_hashed_triplets <- function(texts, n_buckets = 4096L) {
  n <- length(texts)
  if (n == 0L) {
    return(list(i = integer(0), j = integer(0), x = numeric(0), nrow = 0L, ncol = as.integer(n_buckets)))
  }

  row_chunks <- vector("list", n)
  col_chunks <- vector("list", n)
  val_chunks <- vector("list", n)

  for (idx in seq_len(n)) {
    grams <- extract_product_ngrams(texts[[idx]])
    if (length(grams) == 0L) {
      next
    }

    buckets <- vapply(grams, hash_token_bucket, 1L, n_buckets = as.integer(n_buckets))
    uniq_b <- sort(unique(buckets))
    row_chunks[[idx]] <- rep(as.integer(idx), length(uniq_b))
    col_chunks[[idx]] <- as.integer(uniq_b)
    val_chunks[[idx]] <- rep(1.0 / sqrt(as.double(length(uniq_b))), length(uniq_b))
  }

  return(
    list(
      i = unlist(row_chunks, use.names = FALSE),
      j = unlist(col_chunks, use.names = FALSE),
      x = unlist(val_chunks, use.names = FALSE),
      nrow = as.integer(n),
      ncol = as.integer(n_buckets)
    )
  )
}
