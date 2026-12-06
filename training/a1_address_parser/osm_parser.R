decode_opl_text <- function(text) {
  if (!is.character(text) || length(text) != 1L || !nzchar(text)) {
    return("")
  }

  m <- gregexpr("%[0-9a-fA-F]+%", text, perl = TRUE)
  matches <- regmatches(text, m)[[1L]]
  if (length(matches) == 0L) {
    return(text)
  }

  decoded <- vapply(
    matches,
    function(tok) {
      hex_part <- substr(tok, 2L, nchar(tok) - 1L)
      code <- strtoi(hex_part, base = 16L)
      if (is.na(code) || code <= 0L) {
        return("")
      }
      return(intToUtf8(code))
    },
    ""
  )

  regmatches(text, m) <- list(decoded)
  return(text)
}

extract_opl_tag_blob <- function(line) {
  if (!is.character(line) || length(line) != 1L || !nzchar(line)) {
    return("")
  }

  m <- regexec(" T([^ ]*)( |$)", line)
  parts <- regmatches(line, m)[[1L]]
  if (length(parts) < 2L) {
    return("")
  }

  return(parts[[2L]])
}

parse_opl_tags <- function(line) {
  tag_blob <- extract_opl_tag_blob(line)
  if (!nzchar(tag_blob)) {
    return(character(0))
  }

  pairs <- strsplit(tag_blob, ",", fixed = TRUE)[[1L]]
  keys <- character(length(pairs))
  vals <- character(length(pairs))
  keep <- rep(FALSE, length(pairs))

  for (i in seq_along(pairs)) {
    eq_pos <- regexpr("=", pairs[[i]], fixed = TRUE)[[1L]]
    if (eq_pos > 1L) {
      keys[[i]] <- decode_opl_text(substr(pairs[[i]], 1L, eq_pos - 1L))
      vals[[i]] <- decode_opl_text(substring(pairs[[i]], eq_pos + 1L))
      keep[[i]] <- TRUE
    }
  }

  out <- vals[keep]
  names(out) <- keys[keep]
  return(out)
}

extract_streets_from_opl_lines <- function(lines) {
  if (length(lines) == 0L) {
    return(character(0))
  }

  tag_lines <- lines[
    grepl(" T", lines, fixed = TRUE) &
      grepl("highway=", lines, fixed = TRUE) &
      grepl("name=", lines, fixed = TRUE)
  ]
  if (length(tag_lines) == 0L) {
    return(character(0))
  }

  blobs <- sub("^.* T([^ ]*)( .*)?$", "\\1", tag_lines)
  has_hw <- grepl("(^|,)highway=", blobs)
  has_name <- grepl("(^|,)name=", blobs)
  blobs <- blobs[has_hw & has_name]
  if (length(blobs) == 0L) {
    return(character(0))
  }

  raw_encoded <- unique(sub("^(?:.*,)?name=([^,]+).*$", "\\1", blobs, perl = TRUE))
  raw_names <- vapply(
    raw_encoded,
    function(enc) {
      return(trimws(gsub("[[:space:]]+", " ", decode_opl_text(enc))))
    },
    "",
    USE.NAMES = FALSE
  )

  valid <- nzchar(raw_names) &
    nchar(raw_names) >= 4L &
    nchar(raw_names) <= 80L &
    grepl("[A-Za-z]", raw_names) &
    !grepl("https?://", raw_names, ignore.case = TRUE)

  return(sort(unique(raw_names[valid])))
}

first_non_empty_tag <- function(tags, keys) {
  for (k in keys) {
    if (k %in% names(tags)) {
      val <- trimws(gsub("[[:space:]]+", " ", tags[[k]]))
      if (nzchar(val)) {
        return(val)
      }
    }
  }

  return("")
}

format_real_osm_address <- function(parsed, style_idx) {
  pieces <- character(0)
  if (nzchar(parsed$street)) {
    pieces <- c(pieces, parsed$street)
  }

  if (nzchar(parsed$number)) {
    if ((style_idx %% 3L) == 0L) {
      pieces <- c(pieces, parsed$number)
    } else {
      pieces <- c(pieces, paste("No.", parsed$number))
    }
  }

  if (nzchar(parsed$village)) {
    pieces <- c(pieces, parsed$village)
  }

  if (nzchar(parsed$district)) {
    pieces <- c(pieces, parsed$district)
  }

  if (nzchar(parsed$city)) {
    pieces <- c(pieces, parsed$city)
  }

  if (nzchar(parsed$province)) {
    pieces <- c(pieces, parsed$province)
  }

  if (nzchar(parsed$postal_code)) {
    pieces <- c(pieces, parsed$postal_code)
  }

  sep <- if ((style_idx %% 2L) == 0L) ", " else " "
  return(paste(pieces, collapse = sep))
}

extract_osm_addresses_opl <- function(lines, max_records = 5000L, seed = 42L) {
  if (length(lines) == 0L) {
    return(list())
  }

  addr_lines <- lines[grepl("addr:street=", lines, fixed = TRUE)]
  if (length(addr_lines) == 0L) {
    return(list())
  }

  target_max <- as.integer(max_records)
  if (length(addr_lines) > target_max) {
    set.seed(as.integer(seed))
    addr_lines <- addr_lines[sample.int(length(addr_lines))]
  }

  records <- list()
  seen_raw <- new.env(hash = TRUE, parent = emptyenv())
  idx <- 0L

  for (ln in addr_lines) {
    tags <- parse_opl_tags(ln)
    street <- first_non_empty_tag(tags, c("addr:street"))
    if (!nzchar(street) || nchar(street) < 3L || nchar(street) > 80L) {
      next
    }

    number <- first_non_empty_tag(tags, c("addr:housenumber"))
    village <- first_non_empty_tag(tags, c("addr:suburb", "addr:village", "addr:hamlet"))
    district <- first_non_empty_tag(tags, c("addr:district", "addr:city_district"))
    city <- first_non_empty_tag(tags, c("addr:city", "addr:county"))
    province <- first_non_empty_tag(tags, c("addr:province", "addr:state"))
    raw_postal <- first_non_empty_tag(tags, c("addr:postcode"))
    postal <- if (grepl("^[0-9]{5}$", raw_postal)) raw_postal else ""

    extra_fields <- sum(nzchar(c(number, village, district, city, province, postal)))
    if (extra_fields < 1L) {
      next
    }

    idx <- idx + 1L
    gold <- new_parsed_address(
      street = street,
      number = number,
      rt = "",
      rw = "",
      village = village,
      district = district,
      city = city,
      province = province,
      postal_code = postal
    )
    raw_addr <- format_real_osm_address(gold, idx)
    dedup_key <- tolower(raw_addr)
    if (!nzchar(dedup_key) || exists(dedup_key, envir = seen_raw, inherits = FALSE)) {
      next
    }

    assign(dedup_key, TRUE, envir = seen_raw)
    next_id <- length(records) + 1L
    records[[next_id]] <- list(
      doc_id = next_id,
      raw_address = raw_addr,
      tokens = tokenize_address(raw_addr),
      labels = character(0),
      gold = gold,
      osm_full = first_non_empty_tag(tags, c("addr:full"))
    )

    if (next_id >= target_max) {
      break
    }
  }

  return(records)
}

exclude_heldout_streets <- function(all_streets, heldout_records) {
  if (length(all_streets) == 0L || length(heldout_records) == 0L) {
    return(all_streets)
  }

  normalize_key <- function(s) {
    lower <- tolower(trimws(gsub("[[:space:]]+", " ", s)))
    return(sub("^(jalan|jln\\.?|jl\\.?|gang|gg\\.?)\\s+", "", lower))
  }

  held_keys <- unique(vapply(heldout_records, function(r) normalize_key(r$gold$street), ""))
  held_keys <- held_keys[nzchar(held_keys)]
  if (length(held_keys) == 0L) {
    return(all_streets)
  }

  held_env <- make_lookup_env(held_keys)
  street_keys <- vapply(all_streets, normalize_key, "")
  keep <- vapply(
    street_keys,
    function(k) {
      if (!nzchar(k)) {
        return(FALSE)
      }
      return(!exists(k, envir = held_env, inherits = FALSE))
    },
    TRUE
  )

  return(all_streets[keep])
}
