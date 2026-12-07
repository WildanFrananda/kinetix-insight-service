address_crf_feature_columns <- function() {
  return(
    c(
      "lower",
      "shape",
      "prefix2",
      "prefix3",
      "suffix2",
      "suffix3",
      "is_digits",
      "is_postal",
      "is_alnum_mixed",
      "has_dot",
      "is_street_prefix",
      "is_number_prefix",
      "is_rt_marker",
      "is_rw_marker",
      "is_village_prefix",
      "is_district_prefix",
      "is_city_prefix",
      "is_province_prefix",
      "pos_bucket",
      "prev_lower",
      "prev2_lower",
      "next_lower",
      "next2_lower",
      "prev_shape",
      "next_shape",
      "prev_is_comma",
      "next_is_comma",
      "prev_is_street_prefix",
      "prev_is_number_prefix",
      "prev_is_village_prefix",
      "prev_is_district_prefix",
      "prev_is_city_prefix",
      "prev_is_rt_marker",
      "prev_is_rw_marker",
      "in_village",
      "in_district",
      "in_city",
      "in_province",
      "in_city_alias",
      "prev_in_city",
      "next_in_city"
    )
  )
}

canonical_city_aliases <- function() {
  return(
    c(
      jakpus = "Jakarta Pusat",
      jaksel = "Jakarta Selatan",
      jakbar = "Jakarta Barat",
      jaktim = "Jakarta Timur",
      jakut = "Jakarta Utara",
      bdg = "Bandung",
      sby = "Surabaya",
      jogja = "Yogyakarta",
      yogya = "Yogyakarta",
      smg = "Semarang",
      tgr = "Tangerang",
      tangsel = "Tangerang Selatan",
      bks = "Bekasi",
      dpk = "Depok",
      mdn = "Medan",
      mks = "Makassar",
      dps = "Denpasar",
      plg = "Palembang",
      mlg = "Malang",
      solo = "Surakarta"
    )
  )
}

token_word_shape <- function(tokens) {
  shaped <- gsub("[A-Z]+", "X", tokens)
  shaped <- gsub("[a-z]+", "x", shaped)
  shaped <- gsub("[0-9]+", "d", shaped)
  return(shaped)
}

make_lookup_env <- function(vec) {
  env <- new.env(hash = TRUE, parent = emptyenv(), size = max(16L, length(vec)))
  if (length(vec) > 0L) {
    vals <- as.list(rep(TRUE, length(vec)))
    names(vals) <- vec
    list2env(vals, envir = env)
  }

  return(env)
}

match_ngram_gazetteer <- function(lower_tokens, phrase_env) {
  n <- length(lower_tokens)
  hits <- rep(FALSE, n)
  if (n == 0L || is.null(phrase_env)) {
    return(hits)
  }

  use_env <- is.environment(phrase_env)
  if (!use_env && length(phrase_env) == 0L) {
    return(hits)
  }

  for (span in c(3L, 2L, 1L)) {
    if (n < span) {
      next
    }

    for (start_idx in seq_len(n - span + 1L)) {
      end_idx <- start_idx + span - 1L
      phrase <- paste(lower_tokens[start_idx:end_idx], collapse = " ")
      if (!nzchar(phrase)) {
        next
      }

      matched <- if (use_env) {
        exists(phrase, envir = phrase_env, inherits = FALSE)
      } else {
        phrase %in% phrase_env
      }
      if (matched) {
        hits[start_idx:end_idx] <- TRUE
      }
    }
  }

  return(hits)
}

prepare_gazetteer_sets <- function(gazetteer) {
  if (is.list(gazetteer) && isTRUE(gazetteer$is_prepared)) {
    return(gazetteer)
  }

  clean_vec <- function(x) {
    vals <- tolower(trimws(as.character(unlist(x, use.names = FALSE))))
    return(unique(vals[nzchar(vals)]))
  }

  return(
    list(
      is_prepared = TRUE,
      villages = make_lookup_env(clean_vec(gazetteer$villages)),
      districts = make_lookup_env(clean_vec(gazetteer$districts)),
      cities = make_lookup_env(clean_vec(gazetteer$cities)),
      provinces = make_lookup_env(clean_vec(gazetteer$provinces))
    )
  )
}

build_crf_token_features <- function(tokens, gazetteer, doc_id = 1L) {
  n <- length(tokens)
  lower <- tolower(tokens)
  clean_lower <- gsub("\\.$", "", lower)
  sets <- prepare_gazetteer_sets(gazetteer)
  aliases <- names(canonical_city_aliases())

  street_prefixes <- c("jl", "jln", "jalan", "gg", "gang", "komp", "komplek", "perum", "blok", "kav")
  number_prefixes <- c("no", "nomor", "nmr")
  village_prefixes <- c("kel", "kelurahan", "desa", "ds")
  district_prefixes <- c("kec", "kecamatan")
  city_prefixes <- c("kab", "kabupaten", "kota")
  province_prefixes <- c("prov", "provinsi", "dki", "diy")

  is_street_prefix <- clean_lower %in% street_prefixes
  is_number_prefix <- clean_lower %in% number_prefixes
  is_rt_marker <- (clean_lower == "rt") | grepl("^rt\\.?[0-9]+$", lower)
  is_rw_marker <- (clean_lower == "rw") | grepl("^rw\\.?[0-9]+$", lower)
  is_village_prefix <- clean_lower %in% village_prefixes
  is_district_prefix <- clean_lower %in% district_prefixes
  is_city_prefix <- clean_lower %in% city_prefixes
  is_province_prefix <- clean_lower %in% province_prefixes

  shift_chr <- function(vec, offset, pad) {
    if (n == 0L) {
      return(character(0))
    }

    if (offset > 0L) {
      if (n <= offset) {
        return(rep(pad, n))
      }
      return(c(rep(pad, offset), vec[seq_len(n - offset)]))
    }

    step <- -offset
    if (n <= step) {
      return(rep(pad, n))
    }
    return(c(vec[(step + 1L):n], rep(pad, step)))
  }

  shift_lgl <- function(vec, offset) {
    if (n == 0L) {
      return(logical(0))
    }

    if (offset > 0L) {
      if (n <= offset) {
        return(rep(FALSE, n))
      }
      return(c(rep(FALSE, offset), vec[seq_len(n - offset)]))
    }

    step <- -offset
    if (n <= step) {
      return(rep(FALSE, n))
    }
    return(c(vec[(step + 1L):n], rep(FALSE, step)))
  }

  shapes <- token_word_shape(tokens)
  is_comma <- tokens == ","
  in_village_lgl <- match_ngram_gazetteer(clean_lower, sets$villages)
  in_district_lgl <- match_ngram_gazetteer(clean_lower, sets$districts)
  in_city_lgl <- match_ngram_gazetteer(clean_lower, sets$cities)
  in_province_lgl <- match_ngram_gazetteer(clean_lower, sets$provinces)

  rel_pos <- if (n > 1L) (seq_len(n) - 1.0) / (n - 1.0) else 0.0
  pos_bucket <- ifelse(
    rel_pos <= 0.2,
    "start",
    ifelse(
      rel_pos <= 0.4,
      "early",
      ifelse(rel_pos <= 0.65, "mid", ifelse(rel_pos <= 0.85, "late", "end"))
    )
  )

  prefix_n <- function(s, k) {
    return(substr(s, 1L, pmin(nchar(s), k)))
  }

  suffix_n <- function(s, k) {
    len <- nchar(s)
    return(substr(s, pmax(1L, len - k + 1L), len))
  }

  df <- data.frame(
    doc_id = rep(as.integer(doc_id), n),
    token_id = seq_len(n),
    token = tokens,
    lower = lower,
    shape = shapes,
    prefix2 = prefix_n(lower, 2L),
    prefix3 = prefix_n(lower, 3L),
    suffix2 = suffix_n(lower, 2L),
    suffix3 = suffix_n(lower, 3L),
    is_digits = ifelse(grepl("^[0-9]+$", tokens), "1", "0"),
    is_postal = ifelse(grepl("^[0-9]{5}$", tokens), "1", "0"),
    is_alnum_mixed = ifelse(grepl("[A-Za-z]", tokens) & grepl("[0-9]", tokens), "1", "0"),
    has_dot = ifelse(grepl("\\.", tokens), "1", "0"),
    is_street_prefix = ifelse(is_street_prefix, "1", "0"),
    is_number_prefix = ifelse(is_number_prefix, "1", "0"),
    is_rt_marker = ifelse(is_rt_marker, "1", "0"),
    is_rw_marker = ifelse(is_rw_marker, "1", "0"),
    is_village_prefix = ifelse(is_village_prefix, "1", "0"),
    is_district_prefix = ifelse(is_district_prefix, "1", "0"),
    is_city_prefix = ifelse(is_city_prefix, "1", "0"),
    is_province_prefix = ifelse(is_province_prefix, "1", "0"),
    pos_bucket = pos_bucket,
    prev_lower = shift_chr(lower, 1L, "<BOS>"),
    prev2_lower = shift_chr(lower, 2L, "<BOS2>"),
    next_lower = shift_chr(lower, -1L, "<EOS>"),
    next2_lower = shift_chr(lower, -2L, "<EOS2>"),
    prev_shape = shift_chr(shapes, 1L, "<BOS>"),
    next_shape = shift_chr(shapes, -1L, "<EOS>"),
    prev_is_comma = ifelse(shift_lgl(is_comma, 1L), "1", "0"),
    next_is_comma = ifelse(shift_lgl(is_comma, -1L), "1", "0"),
    prev_is_street_prefix = ifelse(shift_lgl(is_street_prefix, 1L), "1", "0"),
    prev_is_number_prefix = ifelse(shift_lgl(is_number_prefix, 1L), "1", "0"),
    prev_is_village_prefix = ifelse(shift_lgl(is_village_prefix, 1L), "1", "0"),
    prev_is_district_prefix = ifelse(shift_lgl(is_district_prefix, 1L), "1", "0"),
    prev_is_city_prefix = ifelse(shift_lgl(is_city_prefix, 1L), "1", "0"),
    prev_is_rt_marker = ifelse(shift_lgl(is_rt_marker, 1L), "1", "0"),
    prev_is_rw_marker = ifelse(shift_lgl(is_rw_marker, 1L), "1", "0"),
    in_village = ifelse(in_village_lgl, "1", "0"),
    in_district = ifelse(in_district_lgl, "1", "0"),
    in_city = ifelse(in_city_lgl, "1", "0"),
    in_province = ifelse(in_province_lgl, "1", "0"),
    in_city_alias = ifelse(clean_lower %in% aliases, "1", "0"),
    prev_in_city = ifelse(shift_lgl(in_city_lgl, 1L), "1", "0"),
    next_in_city = ifelse(shift_lgl(in_city_lgl, -1L), "1", "0"),
    stringsAsFactors = FALSE
  )

  return(df)
}

build_crf_attribute_matrix <- function(feat_df, feature_columns = address_crf_feature_columns()) {
  missing_cols <- setdiff(feature_columns, names(feat_df))
  if (length(missing_cols) > 0L) {
    stop(sprintf("missing CRF feature columns: %s", paste(missing_cols, collapse = ", ")))
  }

  n <- nrow(feat_df)
  k <- length(feature_columns)
  mat <- matrix("", nrow = n, ncol = k)
  colnames(mat) <- feature_columns

  for (j in seq_len(k)) {
    col_name <- feature_columns[[j]]
    mat[, j] <- paste0(col_name, "=", as.character(feat_df[[col_name]]))
  }

  return(mat)
}

title_case_words <- function(text) {
  if (!nzchar(text)) {
    return("")
  }

  words <- strsplit(text, " ", fixed = TRUE)[[1]]
  titled <- vapply(
    words,
    function(w) {
      lw <- tolower(w)
      if (lw %in% c("jl", "jl.", "jln", "jln.", "jalan")) {
        return("Jl.")
      }
      if (lw %in% c("gg", "gg.", "gang")) {
        return("Gg.")
      }
      if (lw %in% c("dki", "diy")) {
        return(toupper(lw))
      }
      return(paste0(toupper(substr(w, 1L, 1L)), tolower(substring(w, 2L))))
    },
    ""
  )

  return(paste(titled, collapse = " "))
}

assemble_tagged_address <- function(tokens, labels) {
  buckets <- list(
    STREET = character(0),
    NUMBER = character(0),
    RT = character(0),
    RW = character(0),
    VILLAGE = character(0),
    DISTRICT = character(0),
    CITY = character(0),
    PROVINCE = character(0),
    POSTAL_CODE = character(0)
  )

  for (i in seq_along(tokens)) {
    raw_lbl <- sub("^[BI]-", "", toupper(labels[[i]]))
    if (raw_lbl %in% names(buckets)) {
      buckets[[raw_lbl]] <- c(buckets[[raw_lbl]], tokens[[i]])
    }
  }

  collapse_clean <- function(vec) {
    if (length(vec) == 0L) {
      return("")
    }

    joined <- paste(vec, collapse = " ")
    return(trimws(gsub("\\s+([,.])", "\\1", joined)))
  }

  pad_rt_rw <- function(vec) {
    if (length(vec) == 0L) {
      return("")
    }

    digits <- gsub("[^0-9]", "", paste(vec, collapse = ""))
    if (!nzchar(digits)) {
      return(collapse_clean(vec))
    }

    num <- suppressWarnings(as.integer(digits))
    if (is.na(num)) {
      return(digits)
    }

    return(sprintf("%03d", num))
  }

  clean_number <- function(vec) {
    raw_num <- collapse_clean(vec)
    if (!nzchar(raw_num)) {
      return("")
    }

    return(trimws(sub("^(no\\.?|nomor|nmr\\.?)\\s*", "", raw_num, ignore.case = TRUE)))
  }

  normalize_city <- function(vec) {
    raw_city <- collapse_clean(vec)
    if (!nzchar(raw_city)) {
      return("")
    }

    stripped <- sub(
      "^(kabupaten|kab\\.?|kota)(\\s+(adm\\.?|administrasi))?\\s+",
      "",
      raw_city,
      ignore.case = TRUE
    )
    aliases <- canonical_city_aliases()
    key <- tolower(gsub("\\.$", "", stripped))
    if (key %in% names(aliases)) {
      return(unname(aliases[[key]]))
    }

    return(title_case_words(stripped))
  }

  return(
    new_parsed_address(
      street = title_case_words(collapse_clean(buckets$STREET)),
      number = clean_number(buckets$NUMBER),
      rt = pad_rt_rw(buckets$RT),
      rw = pad_rt_rw(buckets$RW),
      village = title_case_words(collapse_clean(buckets$VILLAGE)),
      district = title_case_words(collapse_clean(buckets$DISTRICT)),
      city = normalize_city(buckets$CITY),
      province = title_case_words(collapse_clean(buckets$PROVINCE)),
      postal_code = collapse_clean(buckets$POSTAL_CODE)
    )
  )
}
