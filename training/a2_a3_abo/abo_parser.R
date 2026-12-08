convert_weight_to_grams <- function(value, unit) {
  val <- suppressWarnings(as.double(value))
  if (is.na(val) || !is.finite(val) || val <= 0.0) {
    return(NA_real_)
  }

  u <- tolower(trimws(as.character(unit)))
  mult <- switch(u,
    "grams" = 1.0,
    "gram" = 1.0,
    "g" = 1.0,
    "gr" = 1.0,
    "kilograms" = 1000.0,
    "kilogram" = 1000.0,
    "kg" = 1000.0,
    "milligrams" = 0.001,
    "milligram" = 0.001,
    "mg" = 0.001,
    "pounds" = 453.59237,
    "pound" = 453.59237,
    "lb" = 453.59237,
    "lbs" = 453.59237,
    "hundredths_pounds" = 4.5359237,
    "hundredths-pounds" = 4.5359237,
    "ounces" = 28.349523,
    "ounce" = 28.349523,
    "oz" = 28.349523,
    "tons" = 907184.74,
    "ml" = 1.0,
    "l" = 1000.0,
    "cl" = 10.0,
    NA_real_
  )

  if (is.na(mult)) {
    return(NA_real_)
  }

  grams <- val * mult
  if (grams < 1.0 || grams > 1000000.0) {
    return(NA_real_)
  }

  return(grams)
}

convert_length_to_mm <- function(value, unit) {
  val <- suppressWarnings(as.double(value))
  if (is.na(val) || !is.finite(val) || val <= 0.0) {
    return(0.0)
  }

  u <- tolower(trimws(as.character(unit)))
  mult <- switch(u,
    "millimeters" = 1.0,
    "mm" = 1.0,
    "centimeters" = 10.0,
    "cm" = 10.0,
    "inches" = 25.4,
    "inch" = 25.4,
    "in" = 25.4,
    "feet" = 304.8,
    "foot" = 304.8,
    "ft" = 304.8,
    "meters" = 1000.0,
    "meter" = 1000.0,
    "m" = 1000.0,
    0.0
  )

  return(min(20000.0, val * mult))
}

pick_localized_text <- function(entries) {
  if (is.null(entries) || length(entries) == 0L) {
    return("")
  }

  if (is.data.frame(entries)) {
    vals <- as.character(entries$value)
    tags <- if ("language_tag" %in% names(entries)) as.character(entries$language_tag) else rep("", length(vals))
    non_empty <- which(!is.na(vals) & nzchar(trimws(vals)))
    if (length(non_empty) == 0L) {
      return("")
    }
    en_us <- non_empty[tolower(tags[non_empty]) == "en_us"]
    if (length(en_us) > 0L) {
      return(trimws(vals[[en_us[[1L]]]]))
    }
    en_any <- non_empty[startsWith(tolower(tags[non_empty]), "en_")]
    if (length(en_any) > 0L) {
      return(trimws(vals[[en_any[[1L]]]]))
    }
    return(trimws(vals[[non_empty[[1L]]]]))
  }

  if (is.list(entries)) {
    fallback <- ""
    en_fallback <- ""
    for (item in entries) {
      val <- if (!is.null(item$value)) trimws(as.character(item$value[[1L]])) else ""
      if (!nzchar(val)) {
        next
      }
      tag <- if (!is.null(item$language_tag)) tolower(as.character(item$language_tag[[1L]])) else ""
      if (identical(tag, "en_us")) {
        return(val)
      }
      if (!nzchar(en_fallback) && startsWith(tag, "en_")) {
        en_fallback <- val
      }
      if (!nzchar(fallback)) {
        fallback <- val
      }
    }
    if (nzchar(en_fallback)) {
      return(en_fallback)
    }
    return(fallback)
  }

  return("")
}

join_localized_bullets <- function(entries) {
  if (is.null(entries) || length(entries) == 0L) {
    return("")
  }

  texts <- character(0)
  if (is.list(entries)) {
    for (item in entries) {
      val <- if (!is.null(item$value)) trimws(as.character(item$value[[1L]])) else ""
      tag <- if (!is.null(item$language_tag)) tolower(as.character(item$language_tag[[1L]])) else ""
      if (nzchar(val) && (!nzchar(tag) || startsWith(tag, "en_"))) {
        texts <- c(texts, val)
      }
      if (length(texts) >= 4L) {
        break
      }
    }
  }

  return(paste(texts, collapse = " "))
}

extract_abo_dimension_mm <- function(dim_obj, field_name) {
  if (is.null(dim_obj) || is.null(dim_obj[[field_name]])) {
    return(0.0)
  }

  entry <- dim_obj[[field_name]]
  if (!is.null(entry$normalized_value) && !is.null(entry$normalized_value$value)) {
    return(convert_length_to_mm(entry$normalized_value$value, entry$normalized_value$unit))
  }

  if (!is.null(entry$value) && !is.null(entry$unit)) {
    return(convert_length_to_mm(entry$value, entry$unit))
  }

  return(0.0)
}

extract_abo_weight_grams <- function(weight_entries) {
  if (is.null(weight_entries) || length(weight_entries) == 0L) {
    return(NA_real_)
  }

  for (item in weight_entries) {
    if (!is.null(item$normalized_value) && !is.null(item$normalized_value$value)) {
      g <- convert_weight_to_grams(item$normalized_value$value, item$normalized_value$unit)
      if (!is.na(g)) {
        return(g)
      }
    }
    if (!is.null(item$value) && !is.null(item$unit)) {
      g <- convert_weight_to_grams(item$value, item$unit)
      if (!is.na(g)) {
        return(g)
      }
    }
  }

  return(NA_real_)
}

parse_abo_jsonl_lines <- function(lines) {
  non_empty <- lines[nzchar(trimws(lines))]
  n <- length(non_empty)
  if (n == 0L) {
    return(
      data.frame(
        item_id = character(0),
        title = character(0),
        description = character(0),
        brand = character(0),
        product_type = character(0),
        category_slug = character(0),
        weight_grams = numeric(0),
        length_mm = numeric(0),
        width_mm = numeric(0),
        height_mm = numeric(0),
        stringsAsFactors = FALSE
      )
    )
  }

  item_ids <- character(n)
  titles <- character(n)
  descs <- character(n)
  brands <- character(n)
  ptypes <- character(n)
  cats <- character(n)
  weights <- rep(NA_real_, n)
  lens <- numeric(n)
  wids <- numeric(n)
  hgts <- numeric(n)
  keep <- rep(FALSE, n)

  for (i in seq_len(n)) {
    obj <- tryCatch(
      jsonlite::fromJSON(non_empty[[i]], simplifyVector = FALSE),
      error = function(e) {
        return(NULL)
      }
    )
    if (is.null(obj)) {
      next
    }

    title <- pick_localized_text(obj$item_name)
    if (!nzchar(title)) {
      next
    }

    pt_val <- ""
    if (!is.null(obj$product_type) && length(obj$product_type) > 0L) {
      first_pt <- obj$product_type[[1L]]
      if (!is.null(first_pt$value)) {
        pt_val <- as.character(first_pt$value[[1L]])
      }
    }

    cat_slug <- map_abo_product_type(pt_val)
    if (!nzchar(cat_slug)) {
      next
    }

    item_ids[[i]] <- if (!is.null(obj$item_id)) as.character(obj$item_id[[1L]]) else sprintf("row_%d", i)
    titles[[i]] <- title
    descs[[i]] <- join_localized_bullets(obj$bullet_point)
    brands[[i]] <- pick_localized_text(obj$brand)
    ptypes[[i]] <- pt_val
    cats[[i]] <- cat_slug
    weights[[i]] <- extract_abo_weight_grams(obj$item_weight)
    lens[[i]] <- extract_abo_dimension_mm(obj$item_dimensions, "length")
    wids[[i]] <- extract_abo_dimension_mm(obj$item_dimensions, "width")
    hgts[[i]] <- extract_abo_dimension_mm(obj$item_dimensions, "height")
    keep[[i]] <- TRUE
  }

  return(
    data.frame(
      item_id = item_ids[keep],
      title = titles[keep],
      description = descs[keep],
      brand = brands[keep],
      product_type = ptypes[keep],
      category_slug = cats[keep],
      weight_grams = weights[keep],
      length_mm = lens[keep],
      width_mm = wids[keep],
      height_mm = hgts[keep],
      stringsAsFactors = FALSE
    )
  )
}

parse_off_indonesia_pages <- function(json_texts) {
  rows <- list()
  seen <- new.env(hash = TRUE, parent = emptyenv())

  for (txt in json_texts) {
    parsed <- tryCatch(
      jsonlite::fromJSON(txt, simplifyVector = FALSE),
      error = function(e) {
        return(NULL)
      }
    )
    if (is.null(parsed) || is.null(parsed$products)) {
      next
    }

    for (prod in parsed$products) {
      code <- if (!is.null(prod$code)) as.character(prod$code[[1L]]) else ""
      if (!nzchar(code) || exists(code, envir = seen, inherits = FALSE)) {
        next
      }

      name_id <- if (!is.null(prod$product_name_id)) trimws(as.character(prod$product_name_id[[1L]])) else ""
      name_gen <- if (!is.null(prod$product_name)) trimws(as.character(prod$product_name[[1L]])) else ""
      title <- if (nzchar(name_id)) name_id else name_gen
      title <- trimws(gsub("[[:space:]]+", " ", title))
      if (!nzchar(title) || nchar(title) < 3L) {
        next
      }

      qty_str <- if (!is.null(prod$quantity)) trimws(as.character(prod$quantity[[1L]])) else ""
      grams <- NA_real_
      if (!is.null(prod$product_quantity) && !is.null(prod$product_quantity_unit)) {
        grams <- convert_weight_to_grams(prod$product_quantity[[1L]], prod$product_quantity_unit[[1L]])
      }
      if (is.na(grams) && nzchar(qty_str)) {
        cues <- extract_quantity_cues(qty_str)
        eff <- if (cues$weight_grams > 0.0) cues$weight_grams else cues$volume_ml
        if (eff >= 1.0 && eff <= 1000000.0) {
          grams <- eff
        }
      }

      if (is.na(grams)) {
        next
      }

      assign(code, TRUE, envir = seen)
      rows[[length(rows) + 1L]] <- data.frame(
        code = code,
        title = title,
        quantity = qty_str,
        title_with_qty = if (nzchar(qty_str)) paste(title, qty_str) else title,
        category_slug = "grocery-beverages",
        weight_grams = grams,
        stringsAsFactors = FALSE
      )
    }
  }

  if (length(rows) == 0L) {
    return(
      data.frame(
        code = character(0),
        title = character(0),
        quantity = character(0),
        title_with_qty = character(0),
        category_slug = character(0),
        weight_grams = numeric(0),
        stringsAsFactors = FALSE
      )
    )
  }

  return(as.data.frame(data.table::rbindlist(rows, use.names = TRUE)))
}
