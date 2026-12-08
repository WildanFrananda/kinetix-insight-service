log_stage <- function(msg) {
  ts <- format(Sys.time(), tz = "UTC", format = "%Y-%m-%dT%H:%M:%SZ")
  cat(sprintf("[%s] %s\n", ts, msg))
  utils::flush.console()
  return(invisible(TRUE))
}

build_product_sparse_matrix <- function(
  titles,
  descriptions,
  category_slugs,
  length_mm,
  width_mm,
  height_mm,
  n_buckets = 4096L,
  include_category = TRUE
) {
  cat_arg <- if (isTRUE(include_category)) category_slugs else rep("", length(titles))
  dense <- build_product_dense_matrix(
    titles = titles,
    descriptions = descriptions,
    category_slugs = cat_arg,
    length_mm = length_mm,
    width_mm = width_mm,
    height_mm = height_mm
  )
  dense_sparse <- Matrix::Matrix(dense, sparse = TRUE)

  combined_text <- paste(titles, descriptions)
  triplets <- build_hashed_triplets(combined_text, n_buckets = as.integer(n_buckets))
  text_sparse <- Matrix::sparseMatrix(
    i = triplets$i,
    j = triplets$j,
    x = triplets$x,
    dims = c(triplets$nrow, triplets$ncol)
  )

  combined <- Matrix::cbind2(dense_sparse, text_sparse)
  colnames(combined) <- c(product_dense_feature_names(), paste0("h_", seq_len(as.integer(n_buckets))))
  return(combined)
}

assign_group_splits <- function(item_ids, brands, titles, seed = 42L) {
  n <- length(item_ids)
  splits <- character(n)
  for (i in seq_len(n)) {
    b <- tolower(trimws(as.character(brands[[i]])))
    t_norm <- normalize_product_text(titles[[i]])
    first_w <- if (nzchar(t_norm)) strsplit(t_norm, " ", fixed = TRUE)[[1L]][[1L]] else ""
    key <- if (nzchar(b)) paste(b, first_w, sep = "|") else as.character(item_ids[[i]])
    bucket <- hash_token_bucket(paste0(as.character(seed), ":", key), 100L)
    if (bucket <= 80L) {
      splits[[i]] <- "train"
    } else if (bucket <= 90L) {
      splits[[i]] <- "validation"
    } else {
      splits[[i]] <- "test"
    }
  }

  return(splits)
}

write_abo_parquet <- function(df, out_dir, name) {
  out_path <- file.path(out_dir, paste0(name, ".parquet"))
  if (requireNamespace("nanoparquet", quietly = TRUE)) {
    nanoparquet::write_parquet(df, out_path)
    return(out_path)
  }

  if (requireNamespace("arrow", quietly = TRUE)) {
    arrow::write_parquet(df, out_path)
    return(out_path)
  }

  stop("parquet export requires nanoparquet or arrow", call. = FALSE)
}

weight_metrics_to_list <- function(m) {
  return(
    list(
      sample_count = m$sample_count,
      pinball_q10 = round(m$pinball_q10, 4L),
      pinball_q50 = round(m$pinball_q50, 4L),
      pinball_q90 = round(m$pinball_q90, 4L),
      mean_pinball_loss = round(m$mean_pinball_loss, 4L),
      mae_log1p = round(m$mae_log1p, 4L),
      median_ape = round(m$median_ape, 4L),
      coverage_80 = round(m$coverage_80, 4L)
    )
  )
}

category_metrics_to_list <- function(m) {
  return(
    list(
      sample_count = m$sample_count,
      accuracy_top1 = round(m$accuracy_top1, 4L),
      accuracy_top3 = round(m$accuracy_top3, 4L),
      macro_f1 = round(m$macro_f1, 4L),
      per_class = lapply(
        m$per_class,
        function(pc) {
          return(
            list(
              support = pc$support,
              precision = round(pc$precision, 4L),
              recall = round(pc$recall, 4L),
              f1 = round(pc$f1, 4L)
            )
          )
        }
      )
    )
  )
}

train_quantile_booster <- function(x_train, y_train, x_val, y_val, alpha, nrounds, nthreads, seed) {
  dtrain <- lightgbm::lgb.Dataset(data = x_train, label = y_train, free_raw_data = FALSE)
  dval <- lightgbm::lgb.Dataset.create.valid(dtrain, data = x_val, label = y_val)

  params <- list(
    objective = "quantile",
    metric = "quantile",
    alpha = alpha,
    learning_rate = 0.08,
    num_leaves = 63L,
    min_data_in_leaf = 20L,
    feature_fraction = 0.8,
    bagging_fraction = 0.8,
    bagging_freq = 1L,
    num_threads = as.integer(nthreads),
    seed = as.integer(seed),
    verbose = -1L
  )

  booster <- lightgbm::lgb.train(
    params = params,
    data = dtrain,
    nrounds = as.integer(nrounds),
    valids = list(val = dval),
    early_stopping_rounds = 25L,
    verbose = -1L
  )

  return(booster)
}

predict_weight_quantiles <- function(m_q10, m_q50, m_q90, x_mat) {
  p10 <- pmax(1.0, pmin(1000000.0, expm1(as.double(stats::predict(m_q10, x_mat)))))
  p50 <- pmax(p10, pmin(1000000.0, expm1(as.double(stats::predict(m_q50, x_mat)))))
  p90 <- pmax(p50, pmin(1000000.0, expm1(as.double(stats::predict(m_q90, x_mat)))))
  return(list(lower_grams = p10, median_grams = p50, upper_grams = p90))
}

run_a2_a3_training_pipeline <- function(
  abo_df,
  off_id_df,
  export_dir,
  n_buckets_a2 = 4096L,
  n_buckets_a3 = 8192L,
  nrounds_a2 = 300L,
  nrounds_a3 = 250L,
  nthreads = 4L,
  seed = 42L,
  dataset_writer = write_abo_parquet
) {
  if (nrow(abo_df) < 30L) {
    stop("abo_df must contain at least 30 mapped listings", call. = FALSE)
  }

  log_stage(sprintf("Assigning leak-free group splits for %d ABO rows", nrow(abo_df)))
  abo_df$split <- assign_group_splits(abo_df$item_id, abo_df$brand, abo_df$title, seed = seed)
  if (sum(abo_df$split == "validation") == 0L || sum(abo_df$split == "test") == 0L) {
    set.seed(as.integer(seed))
    idx <- sample.int(nrow(abo_df))
    n_tr <- max(1L, as.integer(floor(nrow(abo_df) * 0.7)))
    n_va <- max(1L, as.integer(floor(nrow(abo_df) * 0.15)))
    abo_df$split <- "test"
    abo_df$split[idx[seq_len(n_tr)]] <- "train"
    abo_df$split[idx[(n_tr + 1L):min(nrow(abo_df), n_tr + n_va)]] <- "validation"
  }

  a2_dir <- file.path(export_dir, "a2_weight_model")
  a3_dir <- file.path(export_dir, "a3_category_model")
  ds_dir <- file.path(export_dir, "dataset")
  dir.create(a2_dir, recursive = TRUE, showWarnings = FALSE)
  dir.create(a3_dir, recursive = TRUE, showWarnings = FALSE)
  dir.create(ds_dir, recursive = TRUE, showWarnings = FALSE)

  w_df <- abo_df[is.finite(abo_df$weight_grams) & abo_df$weight_grams > 0.0, , drop = FALSE]
  w_tr <- w_df[w_df$split == "train", , drop = FALSE]
  w_va <- w_df[w_df$split == "validation", , drop = FALSE]
  w_te <- w_df[w_df$split == "test", , drop = FALSE]

  log_stage(sprintf("A2 weight rows: train=%d val=%d test=%d", nrow(w_tr), nrow(w_va), nrow(w_te)))
  x_w_tr <- build_product_sparse_matrix(
    w_tr$title, w_tr$description, w_tr$category_slug,
    w_tr$length_mm, w_tr$width_mm, w_tr$height_mm,
    n_buckets = n_buckets_a2, include_category = TRUE
  )
  x_w_va <- build_product_sparse_matrix(
    w_va$title, w_va$description, w_va$category_slug,
    w_va$length_mm, w_va$width_mm, w_va$height_mm,
    n_buckets = n_buckets_a2, include_category = TRUE
  )
  x_w_te <- build_product_sparse_matrix(
    w_te$title, w_te$description, w_te$category_slug,
    w_te$length_mm, w_te$width_mm, w_te$height_mm,
    n_buckets = n_buckets_a2, include_category = TRUE
  )

  y_w_tr <- log1p(w_tr$weight_grams)
  y_w_va <- log1p(w_va$weight_grams)

  log_stage("Training A2 LightGBM quantile models (q10, q50, q90)")
  m_q10 <- train_quantile_booster(x_w_tr, y_w_tr, x_w_va, y_w_va, 0.10, nrounds_a2, nthreads, seed)
  m_q50 <- train_quantile_booster(x_w_tr, y_w_tr, x_w_va, y_w_va, 0.50, nrounds_a2, nthreads, seed + 1L)
  m_q90 <- train_quantile_booster(x_w_tr, y_w_tr, x_w_va, y_w_va, 0.90, nrounds_a2, nthreads, seed + 2L)

  lightgbm::lgb.save(m_q10, file.path(a2_dir, "weight_q10.txt"))
  lightgbm::lgb.save(m_q50, file.path(a2_dir, "weight_q50.txt"))
  lightgbm::lgb.save(m_q90, file.path(a2_dir, "weight_q90.txt"))

  w_base <- fit_weight_category_baseline(w_tr$weight_grams, w_tr$category_slug)
  w_base_te <- predict_weight_baseline(w_base, w_te$category_slug)
  w_lgb_te <- predict_weight_quantiles(m_q10, m_q50, m_q90, x_w_te)

  a2_base_metrics <- evaluate_weight_predictions(
    w_te$weight_grams, w_base_te$lower_grams, w_base_te$median_grams, w_base_te$upper_grams
  )
  a2_lgb_metrics <- evaluate_weight_predictions(
    w_te$weight_grams, w_lgb_te$lower_grams, w_lgb_te$median_grams, w_lgb_te$upper_grams
  )
  a2_gate_ok <- passes_a2_promotion_gate(a2_lgb_metrics, a2_base_metrics)

  off_eval <- list()
  if (nrow(off_id_df) > 0L) {
    log_stage(sprintf("Evaluating A2 cross-lingual transfer on %d Open Food Facts ID products", nrow(off_id_df)))
    zeros <- rep(0.0, nrow(off_id_df))
    empty_desc <- rep("", nrow(off_id_df))

    x_off_title <- build_product_sparse_matrix(
      off_id_df$title, empty_desc, off_id_df$category_slug,
      zeros, zeros, zeros,
      n_buckets = n_buckets_a2, include_category = TRUE
    )
    x_off_qty <- build_product_sparse_matrix(
      off_id_df$title_with_qty, empty_desc, off_id_df$category_slug,
      zeros, zeros, zeros,
      n_buckets = n_buckets_a2, include_category = TRUE
    )
    off_base_pred <- predict_weight_baseline(w_base, off_id_df$category_slug)
    off_title_pred <- predict_weight_quantiles(m_q10, m_q50, m_q90, x_off_title)
    off_qty_pred <- predict_weight_quantiles(m_q10, m_q50, m_q90, x_off_qty)

    off_eval <- list(
      gazetteer_category_baseline = weight_metrics_to_list(
        evaluate_weight_predictions(
          off_id_df$weight_grams,
          off_base_pred$lower_grams,
          off_base_pred$median_grams,
          off_base_pred$upper_grams
        )
      ),
      lightgbm_title_only = weight_metrics_to_list(
        evaluate_weight_predictions(
          off_id_df$weight_grams,
          off_title_pred$lower_grams,
          off_title_pred$median_grams,
          off_title_pred$upper_grams
        )
      ),
      lightgbm_title_with_quantity = weight_metrics_to_list(
        evaluate_weight_predictions(
          off_id_df$weight_grams,
          off_qty_pred$lower_grams,
          off_qty_pred$median_grams,
          off_qty_pred$upper_grams
        )
      )
    )
  }

  cat_df <- kinetix_category_catalog()
  c_tr <- abo_df[abo_df$split == "train", , drop = FALSE]
  c_va <- abo_df[abo_df$split == "validation", , drop = FALSE]
  c_te <- abo_df[abo_df$split == "test", , drop = FALSE]

  log_stage(sprintf("A3 category rows: train=%d val=%d test=%d", nrow(c_tr), nrow(c_va), nrow(c_te)))
  x_c_tr <- build_product_sparse_matrix(
    c_tr$title, c_tr$description, rep("", nrow(c_tr)),
    c_tr$length_mm, c_tr$width_mm, c_tr$height_mm,
    n_buckets = n_buckets_a3, include_category = FALSE
  )
  x_c_va <- build_product_sparse_matrix(
    c_va$title, c_va$description, rep("", nrow(c_va)),
    c_va$length_mm, c_va$width_mm, c_va$height_mm,
    n_buckets = n_buckets_a3, include_category = FALSE
  )
  x_c_te <- build_product_sparse_matrix(
    c_te$title, c_te$description, rep("", nrow(c_te)),
    c_te$length_mm, c_te$width_mm, c_te$height_mm,
    n_buckets = n_buckets_a3, include_category = FALSE
  )

  y_c_tr <- vapply(c_tr$category_slug, category_slug_to_id, 0L)
  y_c_va <- vapply(c_va$category_slug, category_slug_to_id, 0L)

  log_stage("Training A3 LightGBM multiclass category model (12 Kinetix classes)")
  dc_tr <- lightgbm::lgb.Dataset(data = x_c_tr, label = y_c_tr, free_raw_data = FALSE)
  dc_va <- lightgbm::lgb.Dataset.create.valid(dc_tr, data = x_c_va, label = y_c_va)
  a3_params <- list(
    objective = "multiclass",
    metric = "multi_logloss",
    num_class = nrow(cat_df),
    learning_rate = 0.08,
    num_leaves = 63L,
    min_data_in_leaf = 20L,
    feature_fraction = 0.7,
    bagging_fraction = 0.8,
    bagging_freq = 1L,
    num_threads = as.integer(nthreads),
    seed = as.integer(seed) + 10L,
    verbose = -1L
  )
  m_cat <- lightgbm::lgb.train(
    params = a3_params,
    data = dc_tr,
    nrounds = as.integer(nrounds_a3),
    valids = list(val = dc_va),
    early_stopping_rounds = 20L,
    verbose = -1L
  )

  lightgbm::lgb.save(m_cat, file.path(a3_dir, "category_lgb.txt"))

  raw_cat_pred <- stats::predict(m_cat, x_c_te)
  cat_probs <- if (is.matrix(raw_cat_pred)) {
    raw_cat_pred
  } else {
    matrix(raw_cat_pred, nrow = nrow(c_te), ncol = nrow(cat_df), byrow = TRUE)
  }
  base_cat_probs <- predict_category_keyword(c_te$title, c_te$description)

  a3_base_metrics <- evaluate_category_predictions(c_te$category_slug, base_cat_probs, cat_df$slug)
  a3_lgb_metrics <- evaluate_category_predictions(c_te$category_slug, cat_probs, cat_df$slug)
  a3_gate_ok <- passes_a3_promotion_gate(a3_lgb_metrics, a3_base_metrics)

  trained_ts <- format(Sys.time(), tz = "UTC", format = "%Y-%m-%dT%H:%M:%SZ")
  jsonlite::write_json(
    list(
      model_id = "kinetix-shipping-weight-lgb",
      model_version = "1.0.0",
      format = "lightgbm_text",
      model_files = list(q10 = "weight_q10.txt", q50 = "weight_q50.txt", q90 = "weight_q90.txt"),
      n_hash_buckets = as.integer(n_buckets_a2),
      dense_features = product_dense_feature_names(),
      commit_sha = "0000000000000000000000000000000000000000",
      trained_at_utc = trained_ts,
      r_version = R.version.string
    ),
    file.path(a2_dir, "manifest.json"),
    auto_unbox = TRUE,
    pretty = TRUE
  )

  jsonlite::write_json(
    list(
      model_id = "kinetix-category-suggest-lgb",
      model_version = "1.0.0",
      format = "lightgbm_text",
      model_file = "category_lgb.txt",
      n_hash_buckets = as.integer(n_buckets_a3),
      dense_features = product_dense_feature_names(),
      categories = cat_df,
      commit_sha = "0000000000000000000000000000000000000000",
      trained_at_utc = trained_ts,
      r_version = R.version.string
    ),
    file.path(a3_dir, "manifest.json"),
    auto_unbox = TRUE,
    pretty = TRUE
  )

  eval_report <- list(
    a2_promotion_gate_passed = a2_gate_ok,
    a3_promotion_gate_passed = a3_gate_ok,
    counts = list(
      abo_mapped_total = nrow(abo_df),
      abo_with_weight = nrow(w_df),
      a2_train = nrow(w_tr),
      a2_validation = nrow(w_va),
      a2_test = nrow(w_te),
      a3_train = nrow(c_tr),
      a3_validation = nrow(c_va),
      a3_test = nrow(c_te),
      off_id_eval = nrow(off_id_df)
    ),
    a2_abo_test = list(
      category_quantile_baseline = weight_metrics_to_list(a2_base_metrics),
      lightgbm_quantile = weight_metrics_to_list(a2_lgb_metrics)
    ),
    a2_open_food_facts_indonesia = off_eval,
    a3_abo_test = list(
      keyword_baseline = category_metrics_to_list(a3_base_metrics),
      lightgbm_multiclass = category_metrics_to_list(a3_lgb_metrics)
    )
  )

  jsonlite::write_json(eval_report, file.path(a2_dir, "eval_report.json"), auto_unbox = TRUE, pretty = TRUE)
  jsonlite::write_json(eval_report, file.path(a3_dir, "eval_report.json"), auto_unbox = TRUE, pretty = TRUE)
  jsonlite::write_json(w_base, file.path(a2_dir, "category_weight_baseline.json"), auto_unbox = TRUE, pretty = TRUE)

  dataset_writer(abo_df, ds_dir, "abo_mapped")
  if (nrow(off_id_df) > 0L) {
    dataset_writer(off_id_df, ds_dir, "off_indonesia_eval")
  }

  log_stage(sprintf("Done: a2_gate=%s a3_gate=%s", a2_gate_ok, a3_gate_ok))
  return(eval_report)
}

run_a2_a3_kaggle_cli <- function(args) {
  if (length(args) < 4L) {
    stop("usage: Rscript train_a2_a3_kaggle.R <repo_root> <abo_listings_dir> <off_dir> <export_dir>", call. = FALSE)
  }

  repo_root <- args[[1L]]
  abo_dir <- args[[2L]]
  off_dir <- args[[3L]]
  export_dir <- args[[4L]]

  source(file.path(repo_root, "R", "bootstrap.R"), local = FALSE, encoding = "UTF-8")
  load_service_sources(repo_root)
  source(file.path(repo_root, "training", "a2_a3_abo", "abo_parser.R"), local = FALSE, encoding = "UTF-8")

  gz_files <- sort(list.files(abo_dir, pattern = "\\.json\\.gz$", recursive = TRUE, full.names = TRUE))
  if (length(gz_files) == 0L) {
    stop(sprintf("no listings_*.json.gz found under %s", abo_dir), call. = FALSE)
  }

  log_stage(sprintf("Parsing %d ABO gzipped JSONL shards", length(gz_files)))
  shards <- lapply(
    gz_files,
    function(p) {
      con <- gzfile(p, open = "rt", encoding = "UTF-8")
      on.exit(close(con), add = TRUE)
      return(parse_abo_jsonl_lines(readLines(con, warn = FALSE, encoding = "UTF-8")))
    }
  )
  abo_df <- as.data.frame(data.table::rbindlist(shards, use.names = TRUE))

  off_files <- sort(list.files(off_dir, pattern = "\\.json$", full.names = TRUE))
  off_texts <- vapply(
    off_files,
    function(p) {
      return(paste(readLines(p, warn = FALSE, encoding = "UTF-8"), collapse = "\n"))
    },
    ""
  )
  off_id_df <- parse_off_indonesia_pages(off_texts)

  report <- run_a2_a3_training_pipeline(
    abo_df = abo_df,
    off_id_df = off_id_df,
    export_dir = export_dir
  )

  cat(jsonlite::toJSON(report, auto_unbox = TRUE, pretty = TRUE), "\n")
  if (!isTRUE(report$a2_promotion_gate_passed) || !isTRUE(report$a3_promotion_gate_passed)) {
    stop("promotion gate failed for A2 or A3", call. = FALSE)
  }

  return(invisible(report))
}

if (sys.nframe() == 0L) {
  run_a2_a3_kaggle_cli(commandArgs(trailingOnly = TRUE))
}
