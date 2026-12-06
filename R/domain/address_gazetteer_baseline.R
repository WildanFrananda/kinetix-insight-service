tag_with_gazetteer <- function(tokens, gazetteer) {
  n <- length(tokens)
  if (n == 0L) {
    return(list(parsed = new_parsed_address(), confidence = 0.0, labels = character(0)))
  }

  labels <- rep("O", n)
  lower <- tolower(tokens)
  clean_lower <- gsub("\\.$", "", lower)
  sets <- prepare_gazetteer_sets(gazetteer)
  aliases <- names(canonical_city_aliases())

  in_province <- match_ngram_gazetteer(clean_lower, sets$provinces)
  in_city <- match_ngram_gazetteer(clean_lower, sets$cities) | (clean_lower %in% aliases)
  in_district <- match_ngram_gazetteer(clean_lower, sets$districts)
  in_village <- match_ngram_gazetteer(clean_lower, sets$villages)

  stop_markers <- c(
    ",",
    "/",
    "no",
    "nomor",
    "nmr",
    "rt",
    "rw",
    "kel",
    "kelurahan",
    "desa",
    "ds",
    "kec",
    "kecamatan",
    "kab",
    "kabupaten",
    "kota",
    "prov",
    "provinsi"
  )

  i <- 1L
  while (i <= n) {
    tk <- clean_lower[[i]]
    raw_tk <- lower[[i]]

    if (tk %in% c("jl", "jln", "jalan", "gg", "gang", "komp", "komplek", "perum")) {
      labels[[i]] <- "B-STREET"
      j <- i + 1L
      while (j <= n) {
        nxt <- clean_lower[[j]]
        if ((nxt %in% stop_markers) || grepl("^rt\\.?[0-9]+$", lower[[j]]) || grepl("^rw\\.?[0-9]+$", lower[[j]])) {
          break
        }
        is_admin_hit <- in_city[[j]] || in_province[[j]] || in_district[[j]] || in_village[[j]]
        if (grepl("^[0-9]{5}$", tokens[[j]]) || is_admin_hit) {
          break
        }
        labels[[j]] <- "I-STREET"
        j <- j + 1L
      }
      i <- j
      next
    }

    if (tk %in% c("no", "nomor", "nmr") && i < n) {
      labels[[i + 1L]] <- "B-NUMBER"
      i <- i + 2L
      next
    }

    if (grepl("^no\\.?[0-9]+[a-z]?$", raw_tk)) {
      labels[[i]] <- "B-NUMBER"
      i <- i + 1L
      next
    }

    if (grepl("^rt\\.?[0-9]+$", raw_tk)) {
      labels[[i]] <- "B-RT"
      i <- i + 1L
      next
    }

    if (tk == "rt" && i < n) {
      labels[[i + 1L]] <- "B-RT"
      i <- i + 2L
      next
    }

    if (grepl("^rw\\.?[0-9]+$", raw_tk)) {
      labels[[i]] <- "B-RW"
      i <- i + 1L
      next
    }

    if (tk == "rw" && i < n) {
      labels[[i + 1L]] <- "B-RW"
      i <- i + 2L
      next
    }

    if (tk %in% c("kel", "kelurahan", "desa", "ds") && i < n) {
      labels[[i + 1L]] <- "B-VILLAGE"
      i <- i + 2L
      next
    }

    if (tk %in% c("kec", "kecamatan") && i < n) {
      labels[[i + 1L]] <- "B-DISTRICT"
      i <- i + 2L
      next
    }

    if (tk %in% c("kab", "kabupaten", "kota") && i < n) {
      labels[[i + 1L]] <- "B-CITY"
      i <- i + 2L
      next
    }

    if (tk %in% c("prov", "provinsi") && i < n) {
      labels[[i + 1L]] <- "B-PROVINCE"
      i <- i + 2L
      next
    }

    if (grepl("^[0-9]{5}$", tokens[[i]])) {
      labels[[i]] <- "B-POSTAL_CODE"
      i <- i + 1L
      next
    }

    if (in_province[[i]]) {
      labels[[i]] <- "B-PROVINCE"
    } else if (in_city[[i]]) {
      labels[[i]] <- "B-CITY"
    } else if (in_district[[i]]) {
      labels[[i]] <- "B-DISTRICT"
    } else if (in_village[[i]]) {
      labels[[i]] <- "B-VILLAGE"
    }

    i <- i + 1L
  }

  matched_share <- sum(labels != "O") / max(1.0, as.double(n))
  return(
    list(
      parsed = assemble_tagged_address(tokens, labels),
      confidence = matched_share,
      labels = labels
    )
  )
}
