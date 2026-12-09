normalize_eval_field <- function(value, field_name) {
  s <- tolower(trimws(gsub("[[:space:]]+", " ", as.character(value))))
  if (!nzchar(s)) {
    return("")
  }

  if (identical(field_name, "street")) {
    s <- sub("^(jalan|jln\\.?|jl\\.?)\\s+", "jl. ", s)
    s <- sub("^(gang|gg\\.?)\\s+", "gg. ", s)
  } else if (field_name %in% c("rt", "rw")) {
    digits <- gsub("[^0-9]", "", s)
    if (nzchar(digits)) {
      num <- suppressWarnings(as.integer(digits))
      if (!is.na(num)) {
        return(sprintf("%03d", num))
      }
    }
  } else if (identical(field_name, "city")) {
    s <- sub("^(kabupaten|kab\\.?|kota)(\\s+(adm\\.?|administrasi))?\\s+", "", s)
    aliases <- canonical_city_aliases()
    if (s %in% names(aliases)) {
      s <- tolower(unname(aliases[[s]]))
    }
  } else if (identical(field_name, "province")) {
    s <- sub("^(provinsi|prov\\.?)\\s+", "", s)
    if (s %in% c("daerah khusus ibukota jakarta", "jakarta", "d.k.i. jakarta")) {
      s <- "dki jakarta"
    } else if (s %in% c("daerah istimewa yogyakarta", "diy", "d.i. yogyakarta", "yogyakarta")) {
      s <- "di yogyakarta"
    }
  }

  return(trimws(gsub("[.,]+$", "", s)))
}

get_parsed_address_field <- function(addr, field_name) {
  return(
    switch(field_name,
      street = addr@street,
      number = addr@number,
      rt = addr@rt,
      rw = addr@rw,
      village = addr@village,
      district = addr@district,
      city = addr@city,
      province = addr@province,
      postal_code = addr@postal_code,
      stop(sprintf("unknown parsed_address field: %s", field_name))
    )
  )
}

evaluate_address_predictions <- function(gold_addresses, pred_addresses) {
  n <- length(gold_addresses)
  if (n != length(pred_addresses) || n == 0L) {
    stop("gold_addresses and pred_addresses must have equal non-zero length")
  }

  field_names <- c(
    "street",
    "number",
    "rt",
    "rw",
    "village",
    "district",
    "city",
    "province",
    "postal_code"
  )

  field_metrics <- list()
  active_f1 <- numeric(0)

  for (fn in field_names) {
    tp <- 0L
    fp <- 0L
    fn_cnt <- 0L

    for (i in seq_len(n)) {
      g_val <- normalize_eval_field(get_parsed_address_field(gold_addresses[[i]], fn), fn)
      p_val <- normalize_eval_field(get_parsed_address_field(pred_addresses[[i]], fn), fn)

      if (nzchar(g_val) && nzchar(p_val)) {
        if (identical(g_val, p_val)) {
          tp <- tp + 1L
        } else {
          fp <- fp + 1L
          fn_cnt <- fn_cnt + 1L
        }
      } else if (nzchar(p_val) && !nzchar(g_val)) {
        fp <- fp + 1L
      } else if (nzchar(g_val) && !nzchar(p_val)) {
        fn_cnt <- fn_cnt + 1L
      }
    }

    prec <- if (tp + fp > 0L) as.double(tp) / as.double(tp + fp) else 0.0
    rec <- if (tp + fn_cnt > 0L) as.double(tp) / as.double(tp + fn_cnt) else 0.0
    f1 <- if (prec + rec > 0.0) (2.0 * prec * rec) / (prec + rec) else 0.0
    support <- tp + fn_cnt

    field_metrics[[fn]] <- list(
      tp = tp,
      fp = fp,
      fn = fn_cnt,
      support = support,
      precision = prec,
      recall = rec,
      f1 = f1
    )

    if (support > 0L) {
      active_f1 <- c(active_f1, f1)
    }
  }

  exact_hits <- 0L
  for (i in seq_len(n)) {
    all_ok <- TRUE
    for (fn in field_names) {
      g_val <- normalize_eval_field(get_parsed_address_field(gold_addresses[[i]], fn), fn)
      p_val <- normalize_eval_field(get_parsed_address_field(pred_addresses[[i]], fn), fn)
      if (!identical(g_val, p_val)) {
        all_ok <- FALSE
        break
      }
    }
    if (all_ok) {
      exact_hits <- exact_hits + 1L
    }
  }

  macro_f1 <- if (length(active_f1) > 0L) mean(active_f1) else 0.0
  exact_share <- as.double(exact_hits) / as.double(n)

  return(
    new_address_eval_metrics(
      sample_count = n,
      field_metrics = field_metrics,
      macro_f1 = macro_f1,
      exact_match_share = exact_share
    )
  )
}

passes_a1_promotion_gate <- function(crf_metrics, baseline_metrics) {
  if (!inherits(crf_metrics, "address_eval_metrics") || !inherits(baseline_metrics, "address_eval_metrics")) {
    stop("both metrics arguments must be address_eval_metrics")
  }

  return(
    (crf_metrics@macro_f1 > baseline_metrics@macro_f1) &&
      (crf_metrics@exact_match_share > baseline_metrics@exact_match_share)
  )
}
