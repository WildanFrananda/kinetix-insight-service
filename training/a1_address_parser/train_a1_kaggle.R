records_to_export_frame <- function(records, split_name) {
  n <- length(records)
  if (n == 0L) {
    return(
      data.frame(
        doc_id = integer(0),
        split = character(0),
        raw_address = character(0),
        street = character(0),
        number = character(0),
        rt = character(0),
        rw = character(0),
        village = character(0),
        district = character(0),
        city = character(0),
        province = character(0),
        postal_code = character(0),
        tokens_json = character(0),
        labels_json = character(0),
        stringsAsFactors = FALSE
      )
    )
  }

  extract_field <- function(fn) {
    return(vapply(records, function(r) as.character(get_parsed_address_field(r$gold, fn)), ""))
  }

  to_json_vec <- function(slot) {
    return(
      vapply(
        records,
        function(r) {
          val <- r[[slot]]
          if (is.null(val)) {
            return("[]")
          }
          return(as.character(jsonlite::toJSON(as.character(val), auto_unbox = FALSE)))
        },
        ""
      )
    )
  }

  return(
    data.frame(
      doc_id = vapply(records, function(r) as.integer(r$doc_id), 0L),
      split = rep(as.character(split_name), n),
      raw_address = vapply(records, function(r) as.character(r$raw_address), ""),
      street = extract_field("street"),
      number = extract_field("number"),
      rt = extract_field("rt"),
      rw = extract_field("rw"),
      village = extract_field("village"),
      district = extract_field("district"),
      city = extract_field("city"),
      province = extract_field("province"),
      postal_code = extract_field("postal_code"),
      tokens_json = to_json_vec("tokens"),
      labels_json = to_json_vec("labels"),
      stringsAsFactors = FALSE
    )
  )
}

write_parquet_split <- function(df, out_dir, split_name) {
  out_path <- file.path(out_dir, paste0(split_name, ".parquet"))
  if (requireNamespace("nanoparquet", quietly = TRUE)) {
    nanoparquet::write_parquet(df, out_path)
    return(out_path)
  }

  if (requireNamespace("arrow", quietly = TRUE)) {
    arrow::write_parquet(df, out_path)
    return(out_path)
  }

  stop("parquet export requires either nanoparquet or arrow package", call. = FALSE)
}

build_crf_training_frame <- function(records, prepared_gazetteer) {
  feat_list <- lapply(
    records,
    function(rec) {
      df <- build_crf_token_features(rec$tokens, prepared_gazetteer, doc_id = rec$doc_id)
      df$label <- rec$labels
      return(df)
    }
  )

  return(as.data.frame(data.table::rbindlist(feat_list, use.names = TRUE)))
}

predict_crf_records <- function(crf_model, records, prepared_gazetteer, feat_cols) {
  n <- length(records)
  if (n == 0L) {
    return(list())
  }

  preds <- replicate(n, new_parsed_address(), simplify = FALSE)
  non_empty_idx <- which(vapply(records, function(r) length(r$tokens) > 0L, TRUE))
  if (length(non_empty_idx) == 0L) {
    return(preds)
  }

  feat_list <- lapply(
    non_empty_idx,
    function(i) {
      return(build_crf_token_features(records[[i]]$tokens, prepared_gazetteer, doc_id = i))
    }
  )
  all_feats <- as.data.frame(data.table::rbindlist(feat_list, use.names = TRUE))
  crf_x <- build_crf_attribute_matrix(all_feats, feat_cols)
  out <- stats::predict(crf_model, newdata = crf_x, group = all_feats$doc_id)
  label_groups <- split(as.character(out$label), all_feats$doc_id)

  for (i in non_empty_idx) {
    key <- as.character(i)
    preds[[i]] <- assemble_tagged_address(records[[i]]$tokens, label_groups[[key]])
  }

  return(preds)
}

predict_gazetteer_records <- function(records, prepared_gazetteer) {
  return(
    lapply(
      records,
      function(rec) {
        return(tag_with_gazetteer(rec$tokens, prepared_gazetteer)$parsed)
      }
    )
  )
}

metrics_to_report_list <- function(metrics) {
  return(
    list(
      sample_count = metrics@sample_count,
      macro_f1 = round(metrics@macro_f1, 4L),
      exact_match_share = round(metrics@exact_match_share, 4L),
      fields = lapply(
        metrics@field_metrics,
        function(fm) {
          return(
            list(
              support = fm$support,
              precision = round(fm$precision, 4L),
              recall = round(fm$recall, 4L),
              f1 = round(fm$f1, 4L)
            )
          )
        }
      )
    )
  )
}

run_a1_training_pipeline <- function(
  wilayah_sql_path,
  highways_opl_path,
  addr_opl_path,
  export_dir,
  train_count = 50000L,
  val_count = 5000L,
  test_max = 5000L,
  max_iter = 150L,
  c1 = 0.1,
  c2 = 0.1,
  seed = 42L,
  source_metadata = list(),
  dataset_writer = write_parquet_split
) {
  wilayah_lines <- readLines(wilayah_sql_path, warn = FALSE, encoding = "UTF-8")
  regions_df <- parse_wilayah_sql_lines(wilayah_lines)
  if (nrow(regions_df) == 0L) {
    stop("no regions parsed from wilayah SQL input", call. = FALSE)
  }

  highway_lines <- readLines(highways_opl_path, warn = FALSE, encoding = "UTF-8")
  all_streets <- extract_streets_from_opl_lines(highway_lines)
  if (length(all_streets) == 0L) {
    stop("no highway street names extracted from OSM OPL input", call. = FALSE)
  }

  addr_lines <- readLines(addr_opl_path, warn = FALSE, encoding = "UTF-8")
  real_osm_records <- extract_osm_addresses_opl(
    addr_lines,
    max_records = test_max,
    seed = seed + 300L
  )
  if (length(real_osm_records) == 0L) {
    stop("no real OSM addr:* records extracted from OPL input", call. = FALSE)
  }

  train_streets <- exclude_heldout_streets(all_streets, real_osm_records)
  if (length(train_streets) == 0L) {
    stop("all streets were excluded by anti-leakage filter", call. = FALSE)
  }

  gazetteer_raw <- build_gazetteer_from_regions(regions_df)
  prepared_gaz <- prepare_gazetteer_sets(gazetteer_raw)

  train_records <- generate_synthetic_addresses(
    regions_df = regions_df,
    streets = train_streets,
    count = as.integer(train_count),
    seed = as.integer(seed)
  )
  val_records <- generate_synthetic_addresses(
    regions_df = regions_df,
    streets = train_streets,
    count = as.integer(val_count),
    seed = as.integer(seed) + 100L
  )

  feat_cols <- address_crf_feature_columns()
  train_df <- build_crf_training_frame(train_records, prepared_gaz)
  crf_x <- build_crf_attribute_matrix(train_df, feat_cols)

  dataset_dir <- file.path(export_dir, "dataset")
  model_dir <- file.path(export_dir, "model")
  dir.create(dataset_dir, recursive = TRUE, showWarnings = FALSE)
  dir.create(model_dir, recursive = TRUE, showWarnings = FALSE)

  crf_path <- file.path(model_dir, "address.crfsuite")
  min_freq <- if (length(train_records) >= 1000L) 3L else 1L
  crfsuite::crf(
    y = train_df$label,
    x = crf_x,
    group = train_df$doc_id,
    method = "lbfgs",
    file = crf_path,
    options = list(
      max_iterations = as.integer(max_iter),
      c1 = c1,
      c2 = c2,
      feature.minfreq = min_freq
    )
  )

  crf_model <- crfsuite::as.crf(crf_path)

  val_gold <- lapply(val_records, function(r) r$gold)
  val_base_preds <- predict_gazetteer_records(val_records, prepared_gaz)
  val_crf_preds <- predict_crf_records(crf_model, val_records, prepared_gaz, feat_cols)
  val_base_metrics <- evaluate_address_predictions(val_gold, val_base_preds)
  val_crf_metrics <- evaluate_address_predictions(val_gold, val_crf_preds)

  osm_gold <- lapply(real_osm_records, function(r) r$gold)
  osm_base_preds <- predict_gazetteer_records(real_osm_records, prepared_gaz)
  osm_crf_preds <- predict_crf_records(crf_model, real_osm_records, prepared_gaz, feat_cols)
  osm_base_metrics <- evaluate_address_predictions(osm_gold, osm_base_preds)
  osm_crf_metrics <- evaluate_address_predictions(osm_gold, osm_crf_preds)

  gate_passed <- passes_a1_promotion_gate(osm_crf_metrics, osm_base_metrics)

  dataset_writer(records_to_export_frame(train_records, "train"), dataset_dir, "train")
  dataset_writer(records_to_export_frame(val_records, "validation"), dataset_dir, "validation")
  dataset_writer(records_to_export_frame(real_osm_records, "test_osm_real"), dataset_dir, "test_osm_real")

  jsonlite::write_json(
    gazetteer_raw,
    file.path(model_dir, "gazetteer.json"),
    auto_unbox = TRUE
  )

  manifest <- list(
    model_id = "indonesian-address-crf",
    model_version = "1.0.0",
    format = "crfsuite",
    model_file = "address.crfsuite",
    feature_columns = feat_cols,
    commit_sha = "0000000000000000000000000000000000000000",
    trained_at_utc = format(Sys.time(), tz = "UTC", format = "%Y-%m-%dT%H:%M:%SZ"),
    r_version = R.version.string
  )
  jsonlite::write_json(
    manifest,
    file.path(model_dir, "manifest.json"),
    auto_unbox = TRUE,
    pretty = TRUE
  )

  eval_report <- list(
    promotion_gate_passed = gate_passed,
    counts = list(
      regions = nrow(regions_df),
      streets_total = length(all_streets),
      streets_train_leak_free = length(train_streets),
      streets_excluded_for_leakage = length(all_streets) - length(train_streets),
      train_synthetic = length(train_records),
      validation_synthetic = length(val_records),
      test_osm_real = length(real_osm_records)
    ),
    validation_synthetic = list(
      gazetteer_baseline = metrics_to_report_list(val_base_metrics),
      crfsuite = metrics_to_report_list(val_crf_metrics)
    ),
    test_osm_real = list(
      gazetteer_baseline = metrics_to_report_list(osm_base_metrics),
      crfsuite = metrics_to_report_list(osm_crf_metrics)
    )
  )
  jsonlite::write_json(
    eval_report,
    file.path(model_dir, "eval_report.json"),
    auto_unbox = TRUE,
    pretty = TRUE
  )

  full_meta <- c(
    source_metadata,
    list(
      generated_at_utc = format(Sys.time(), tz = "UTC", format = "%Y-%m-%dT%H:%M:%SZ"),
      counts = eval_report$counts,
      seed = as.integer(seed)
    )
  )
  jsonlite::write_json(
    full_meta,
    file.path(dataset_dir, "source_metadata.json"),
    auto_unbox = TRUE,
    pretty = TRUE
  )

  return(eval_report)
}

run_a1_kaggle_cli <- function(args) {
  if (length(args) < 5L) {
    stop(
      paste(
        "usage: Rscript train_a1_kaggle.R <repo_root> <wilayah_sql>",
        "<highways_opl> <addr_opl> <export_dir> [train_n] [val_n] [test_max] [max_iter]"
      ),
      call. = FALSE
    )
  }

  repo_root <- args[[1L]]
  wilayah_sql <- args[[2L]]
  highways_opl <- args[[3L]]
  addr_opl <- args[[4L]]
  export_dir <- args[[5L]]
  train_n <- if (length(args) >= 6L) as.integer(args[[6L]]) else 50000L
  val_n <- if (length(args) >= 7L) as.integer(args[[7L]]) else 5000L
  test_max <- if (length(args) >= 8L) as.integer(args[[8L]]) else 5000L
  max_iter <- if (length(args) >= 9L) as.integer(args[[9L]]) else 150L

  source(file.path(repo_root, "R", "bootstrap.R"), local = FALSE, encoding = "UTF-8")
  load_service_sources(repo_root)
  source(
    file.path(repo_root, "training", "a1_address_parser", "osm_parser.R"),
    local = FALSE,
    encoding = "UTF-8"
  )

  report <- run_a1_training_pipeline(
    wilayah_sql_path = wilayah_sql,
    highways_opl_path = highways_opl,
    addr_opl_path = addr_opl,
    export_dir = export_dir,
    train_count = train_n,
    val_count = val_n,
    test_max = test_max,
    max_iter = max_iter,
    source_metadata = list(
      wilayah_repo = "https://github.com/cahyadsn/wilayah",
      wilayah_commit = "c2eff0881e3c75b8822f8c84ea9d23affc11aadb",
      wilayah_license = "MIT",
      osm_pbf_url = "https://download.geofabrik.de/asia/indonesia/indonesia-latest.osm.pbf",
      osm_license = "ODbL-1.0"
    )
  )

  cat(jsonlite::toJSON(report, auto_unbox = TRUE, pretty = TRUE), "\n")
  if (!isTRUE(report$promotion_gate_passed)) {
    stop("promotion gate failed: CRF did not beat gazetteer baseline on real OSM test set", call. = FALSE)
  }

  return(invisible(report))
}

if (sys.nframe() == 0L) {
  run_a1_kaggle_cli(commandArgs(trailingOnly = TRUE))
}
