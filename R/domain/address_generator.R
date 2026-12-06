parse_wilayah_sql_lines <- function(lines) {
  row_lines <- lines[grepl("^\\('[0-9.]+','[^']+'\\)[,;]?\\s*$", lines)]
  if (length(row_lines) == 0L) {
    return(
      data.frame(
        village = character(0),
        district = character(0),
        city = character(0),
        province = character(0),
        stringsAsFactors = FALSE
      )
    )
  }

  codes <- sub("^\\('([0-9.]+)','.*$", "\\1", row_lines)
  names_raw <- sub("^\\('[0-9.]+','([^']+)'\\)[,;]?\\s*$", "\\1", row_lines)
  names_clean <- trimws(gsub("''", "'", names_raw, fixed = TRUE))

  prov_idx <- nchar(codes) == 2L
  city_idx <- nchar(codes) == 5L
  dist_idx <- nchar(codes) == 8L
  vill_idx <- nchar(codes) == 13L

  prov_map <- names_clean[prov_idx]
  names(prov_map) <- codes[prov_idx]
  city_map <- names_clean[city_idx]
  names(city_map) <- codes[city_idx]
  dist_map <- names_clean[dist_idx]
  names(dist_map) <- codes[dist_idx]

  v_codes <- codes[vill_idx]
  v_names <- names_clean[vill_idx]
  d_keys <- substr(v_codes, 1L, 8L)
  c_keys <- substr(v_codes, 1L, 5L)
  p_keys <- substr(v_codes, 1L, 2L)

  df <- data.frame(
    village = v_names,
    district = unname(dist_map[d_keys]),
    city = unname(city_map[c_keys]),
    province = unname(prov_map[p_keys]),
    stringsAsFactors = FALSE
  )

  keep <- !is.na(df$district) & !is.na(df$city) & !is.na(df$province)
  return(df[keep, , drop = FALSE])
}

strip_city_admin_prefix <- function(city_name) {
  return(
    trimws(
      sub(
        "^(Kabupaten|Kab\\.?|Kota)(\\s+(Adm\\.?|Administrasi))?\\s+",
        "",
        as.character(city_name),
        ignore.case = TRUE
      )
    )
  )
}

build_gazetteer_from_regions <- function(regions_df) {
  clean_unique <- function(vec) {
    vals <- tolower(trimws(as.character(vec)))
    return(sort(unique(vals[nzchar(vals)])))
  }

  cities_stripped <- strip_city_admin_prefix(regions_df$city)
  cities_all <- unique(c(clean_unique(cities_stripped), clean_unique(regions_df$city)))

  return(
    list(
      villages = clean_unique(regions_df$village),
      districts = clean_unique(regions_df$district),
      cities = sort(cities_all),
      provinces = clean_unique(regions_df$province)
    )
  )
}

apply_typo_noise <- function(word) {
  len <- nchar(word)
  if (len < 5L || grepl("[^A-Za-z]", word)) {
    return(word)
  }

  pos <- sample.int(len - 2L, 1L) + 1L
  chars <- strsplit(word, "", fixed = TRUE)[[1]]
  tmp <- chars[[pos]]
  chars[[pos]] <- chars[[pos + 1L]]
  chars[[pos + 1L]] <- tmp
  return(paste(chars, collapse = ""))
}

abbreviate_city_name <- function(city_name) {
  clean <- strip_city_admin_prefix(city_name)
  lower <- tolower(clean)
  reverse_map <- list(
    "jakarta pusat" = c("Jakpus", "Jakarta Pusat", "Kota Jakarta Pusat"),
    "jakarta selatan" = c("Jaksel", "Jakarta Selatan"),
    "jakarta barat" = c("Jakbar", "Jakarta Barat"),
    "jakarta timur" = c("Jaktim", "Jakarta Timur"),
    "jakarta utara" = c("Jakut", "Jakarta Utara"),
    "bandung" = c("Bdg", "Bandung", "Kota Bandung"),
    "surabaya" = c("Sby", "Surabaya"),
    "yogyakarta" = c("Jogja", "Yogya", "Yogyakarta"),
    "semarang" = c("Smg", "Semarang"),
    "tangerang" = c("Tgr", "Tangerang"),
    "bekasi" = c("Bks", "Bekasi"),
    "depok" = c("Dpk", "Depok"),
    "medan" = c("Mdn", "Medan"),
    "makassar" = c("Mks", "Makassar"),
    "denpasar" = c("Dps", "Denpasar")
  )

  if (lower %in% names(reverse_map)) {
    choices <- reverse_map[[lower]]
    return(choices[[sample.int(length(choices), 1L)]])
  }

  prefix_style <- sample.int(3L, 1L)
  if (prefix_style == 1L) {
    return(clean)
  }

  if (prefix_style == 2L && grepl("^Kabupaten\\s+", city_name, ignore.case = TRUE)) {
    return(sub("^Kabupaten\\s+", "Kab. ", city_name, ignore.case = TRUE))
  }

  return(city_name)
}

tag_span_tokens <- function(text_val, tag_name) {
  toks <- tokenize_address(text_val)
  if (length(toks) == 0L) {
    return(list(tokens = character(0), labels = character(0)))
  }

  lbls <- c(paste0("B-", tag_name), rep(paste0("I-", tag_name), length(toks) - 1L))
  return(list(tokens = toks, labels = lbls))
}

generate_synthetic_addresses <- function(regions_df, streets, count, seed = 42L) {
  if (nrow(regions_df) == 0L || length(streets) == 0L || count < 1L) {
    stop("regions_df, streets, and positive count are required")
  }

  set.seed(as.integer(seed))
  street_prefixes <- c("Jl.", "Jl", "Jln.", "Jln", "Jalan", "Gg.", "Gg", "Gang")
  num_prefixes <- c("No.", "No", "no.", "Nomor", "")
  kel_prefixes <- c("Kel.", "Kel", "Kelurahan", "")
  kec_prefixes <- c("Kec.", "Kec", "Kecamatan", "")
  prov_prefixes <- c("Prov.", "", "")

  chance <- function(prob) {
    return(sample.int(10000L, 1L) <= as.integer(prob * 10000.0))
  }

  make_o_part <- function(txt) {
    toks <- tokenize_address(txt)
    return(list(tokens = toks, labels = rep("O", length(toks))))
  }

  records <- vector("list", count)
  for (i in seq_len(count)) {
    reg_row <- regions_df[sample.int(nrow(regions_df), 1L), , drop = FALSE]
    raw_street <- streets[[sample.int(length(streets), 1L)]]
    bare_street <- sub("^(Jalan|Jln\\.?|Jl\\.?|Gang|Gg\\.?)\\s+", "", raw_street, ignore.case = TRUE)

    if (chance(0.08)) {
      words <- strsplit(bare_street, " ", fixed = TRUE)[[1]]
      if (length(words) > 0L) {
        w_idx <- sample.int(length(words), 1L)
        words[[w_idx]] <- apply_typo_noise(words[[w_idx]])
        bare_street <- paste(words, collapse = " ")
      }
    }

    st_pref <- street_prefixes[[sample.int(length(street_prefixes), 1L)]]
    if (chance(0.10)) {
      street_surface <- bare_street
      gold_street <- bare_street
    } else {
      street_surface <- paste(st_pref, bare_street)
      gold_street <- paste(
        if (tolower(gsub("\\.$", "", st_pref)) %in% c("gg", "gang")) "Gg." else "Jl.",
        bare_street
      )
    }

    parts <- list()
    parts[[length(parts) + 1L]] <- tag_span_tokens(street_surface, "STREET")

    gold_number <- ""
    if (chance(0.82)) {
      num_val <- as.character(sample.int(250L, 1L))
      if (chance(0.25)) {
        num_val <- paste0(num_val, LETTERS[[sample.int(6L, 1L)]])
      }
      gold_number <- num_val
      if (chance(0.12)) {
        parts[[length(parts) + 1L]] <- tag_span_tokens(paste0("no.", num_val), "NUMBER")
      } else {
        np <- num_prefixes[[sample.int(length(num_prefixes), 1L)]]
        if (nzchar(np)) {
          parts[[length(parts) + 1L]] <- make_o_part(np)
        }
        parts[[length(parts) + 1L]] <- tag_span_tokens(num_val, "NUMBER")
      }
    }

    gold_rt <- ""
    gold_rw <- ""
    if (chance(0.45)) {
      rt_int <- sample.int(20L, 1L)
      rw_int <- sample.int(15L, 1L)
      gold_rt <- sprintf("%03d", rt_int)
      gold_rw <- sprintf("%03d", rw_int)
      rt_style <- sample.int(3L, 1L)
      if (rt_style == 1L) {
        parts[[length(parts) + 1L]] <- list(tokens = c("RT"), labels = c("O"))
        parts[[length(parts) + 1L]] <- tag_span_tokens(gold_rt, "RT")
        parts[[length(parts) + 1L]] <- list(tokens = c("/", "RW"), labels = c("O", "O"))
        parts[[length(parts) + 1L]] <- tag_span_tokens(gold_rw, "RW")
      } else if (rt_style == 2L) {
        parts[[length(parts) + 1L]] <- tag_span_tokens(paste0("rt", rt_int), "RT")
        parts[[length(parts) + 1L]] <- list(tokens = c("/"), labels = c("O"))
        parts[[length(parts) + 1L]] <- tag_span_tokens(paste0("rw", rw_int), "RW")
      } else {
        parts[[length(parts) + 1L]] <- list(tokens = c("RT"), labels = c("O"))
        parts[[length(parts) + 1L]] <- tag_span_tokens(sprintf("%02d", rt_int), "RT")
        parts[[length(parts) + 1L]] <- list(tokens = c("RW"), labels = c("O"))
        parts[[length(parts) + 1L]] <- tag_span_tokens(sprintf("%02d", rw_int), "RW")
      }
    }

    gold_village <- ""
    if (chance(0.68)) {
      gold_village <- reg_row$village[[1L]]
      kp <- kel_prefixes[[sample.int(length(kel_prefixes), 1L)]]
      if (nzchar(kp)) {
        parts[[length(parts) + 1L]] <- make_o_part(kp)
      }
      parts[[length(parts) + 1L]] <- tag_span_tokens(gold_village, "VILLAGE")
    }

    gold_district <- ""
    if (chance(0.72)) {
      gold_district <- reg_row$district[[1L]]
      dp <- kec_prefixes[[sample.int(length(kec_prefixes), 1L)]]
      if (nzchar(dp)) {
        parts[[length(parts) + 1L]] <- make_o_part(dp)
      }
      parts[[length(parts) + 1L]] <- tag_span_tokens(gold_district, "DISTRICT")
    }

    gold_city <- ""
    if (chance(0.90)) {
      city_canonical <- strip_city_admin_prefix(reg_row$city[[1L]])
      gold_city <- city_canonical
      city_surface <- abbreviate_city_name(reg_row$city[[1L]])
      if (grepl("^(Kab\\.|Kota|Kabupaten)(\\s+(Adm\\.?|Administrasi))?\\s+", city_surface, ignore.case = TRUE)) {
        city_rest <- strip_city_admin_prefix(city_surface)
        pref_len <- nchar(city_surface) - nchar(city_rest)
        city_pref <- trimws(substr(city_surface, 1L, pref_len))
        parts[[length(parts) + 1L]] <- make_o_part(city_pref)
        parts[[length(parts) + 1L]] <- tag_span_tokens(city_rest, "CITY")
      } else {
        parts[[length(parts) + 1L]] <- tag_span_tokens(city_surface, "CITY")
      }
    }

    gold_province <- ""
    if (chance(0.45)) {
      gold_province <- reg_row$province[[1L]]
      pp <- prov_prefixes[[sample.int(length(prov_prefixes), 1L)]]
      if (nzchar(pp)) {
        parts[[length(parts) + 1L]] <- make_o_part(pp)
      }
      parts[[length(parts) + 1L]] <- tag_span_tokens(gold_province, "PROVINCE")
    }

    gold_postal <- ""
    if (chance(0.60)) {
      gold_postal <- sprintf("%05d", sample(10110L:99999L, 1L))
      parts[[length(parts) + 1L]] <- tag_span_tokens(gold_postal, "POSTAL_CODE")
    }

    if (chance(0.12) && length(parts) >= 4L) {
      idx_a <- length(parts) - 1L
      idx_b <- length(parts)
      tmp_p <- parts[[idx_a]]
      parts[[idx_a]] <- parts[[idx_b]]
      parts[[idx_b]] <- tmp_p
    }

    use_commas <- chance(0.50)
    all_tokens <- character(0)
    all_labels <- character(0)
    for (p_idx in seq_along(parts)) {
      all_tokens <- c(all_tokens, parts[[p_idx]]$tokens)
      all_labels <- c(all_labels, parts[[p_idx]]$labels)
      if (use_commas && p_idx < length(parts) && chance(0.45)) {
        all_tokens <- c(all_tokens, ",")
        all_labels <- c(all_labels, "O")
      }
    }

    case_roll <- sample.int(100L, 1L)
    if (case_roll <= 45L) {
      all_tokens <- tolower(all_tokens)
    } else if (case_roll <= 58L) {
      all_tokens <- toupper(all_tokens)
    }

    records[[i]] <- list(
      doc_id = i,
      raw_address = gsub("\\s+,", ",", paste(all_tokens, collapse = " ")),
      tokens = all_tokens,
      labels = all_labels,
      gold = new_parsed_address(
        street = gold_street,
        number = gold_number,
        rt = gold_rt,
        rw = gold_rw,
        village = gold_village,
        district = gold_district,
        city = gold_city,
        province = gold_province,
        postal_code = gold_postal
      )
    )
  }

  return(records)
}
