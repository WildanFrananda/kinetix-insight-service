testthat::test_that("parse_wilayah_sql_lines and build_gazetteer_from_regions parse hierarchical Indonesian regions", {
  sql_lines <- c(
    "INSERT INTO wilayah (kode, nama) VALUES",
    "('31','DKI Jakarta'),",
    "('31.71','Kota Adm. Jakarta Pusat'),",
    "('31.71.06','Menteng'),",
    "('31.71.06.1001','Menteng'),",
    "('31.71.06.1002','Pegangsaan'),",
    "('32','Jawa Barat'),",
    "('32.73','Kota Bandung'),",
    "('32.73.09','Lengkong'),",
    "('32.73.09.1001','Cijagra');"
  )

  regions <- parse_wilayah_sql_lines(sql_lines)
  testthat::expect_equal(nrow(regions), 3L)
  testthat::expect_equal(regions$village, c("Menteng", "Pegangsaan", "Cijagra"))
  testthat::expect_equal(regions$district, c("Menteng", "Menteng", "Lengkong"))
  testthat::expect_equal(regions$city[[1L]], "Kota Adm. Jakarta Pusat")
  testthat::expect_equal(regions$province[[3L]], "Jawa Barat")

  gaz <- build_gazetteer_from_regions(regions)
  testthat::expect_true("menteng" %in% gaz$villages)
  testthat::expect_true("lengkong" %in% gaz$districts)
  testthat::expect_true("jakarta pusat" %in% gaz$cities)
  testthat::expect_true("bandung" %in% gaz$cities)
  testthat::expect_true("dki jakarta" %in% gaz$provinces)
})

testthat::test_that("build_crf_token_features detects multi-word gazetteer phrases and aliases", {
  gaz <- list(
    villages = c("karet semanggi"),
    districts = c("kebayoran baru"),
    cities = c("jakarta selatan", "bandung"),
    provinces = c("dki jakarta")
  )

  tokens <- tokenize_address("Jl. Jenderal Sudirman No. 12A, Kebayoran Baru, Jaksel, DKI Jakarta 12190")
  feat_df <- build_crf_token_features(tokens, gaz, doc_id = 7L)

  testthat::expect_true(all(address_crf_feature_columns() %in% names(feat_df)))
  testthat::expect_equal(unique(feat_df$doc_id), 7L)
  testthat::expect_equal(feat_df$is_street_prefix[[1L]], "1")
  testthat::expect_equal(feat_df$in_district[[which(tolower(tokens) == "kebayoran")]], "1")
  testthat::expect_equal(feat_df$in_district[[which(tolower(tokens) == "baru")]], "1")
  testthat::expect_equal(feat_df$in_city_alias[[which(tolower(tokens) == "jaksel")]], "1")
  testthat::expect_equal(feat_df$is_postal[[which(tokens == "12190")]], "1")
})

testthat::test_that("generate_synthetic_addresses is deterministic and produces valid BIO sequences", {
  regions <- data.frame(
    village = c("Menteng", "Pegangsaan", "Cijagra"),
    district = c("Menteng", "Menteng", "Lengkong"),
    city = c("Kota Adm. Jakarta Pusat", "Kota Adm. Jakarta Pusat", "Kota Bandung"),
    province = c("DKI Jakarta", "DKI Jakarta", "Jawa Barat"),
    stringsAsFactors = FALSE
  )
  streets <- c("Jalan Merdeka", "Jalan Asia Afrika", "Gang Melati")

  run_a <- generate_synthetic_addresses(regions, streets, count = 20L, seed = 99L)
  run_b <- generate_synthetic_addresses(regions, streets, count = 20L, seed = 99L)

  testthat::expect_equal(length(run_a), 20L)
  testthat::expect_identical(run_a[[1L]]$raw_address, run_b[[1L]]$raw_address)
  testthat::expect_identical(run_a[[1L]]$labels, run_b[[1L]]$labels)
  testthat::expect_true(all(vapply(run_a, function(r) length(r$tokens) == length(r$labels), TRUE)))
})

testthat::test_that("evaluate_address_predictions and promotion gate compare models cleanly", {
  gold <- list(
    new_parsed_address(
      street = "Jl. Sudirman",
      number = "12",
      city = "Jakarta Selatan",
      province = "DKI Jakarta",
      postal_code = "12190"
    ),
    new_parsed_address(
      street = "Gg. Melati",
      number = "4B",
      rt = "003",
      rw = "005",
      city = "Bandung",
      postal_code = "40115"
    )
  )

  good_pred <- list(
    new_parsed_address(
      street = "Jalan Sudirman",
      number = "12",
      city = "Jaksel",
      province = "Daerah Khusus Ibukota Jakarta",
      postal_code = "12190"
    ),
    new_parsed_address(
      street = "Gang Melati",
      number = "4B",
      rt = "3",
      rw = "5",
      city = "Kota Bandung",
      postal_code = "40115"
    )
  )

  weak_pred <- list(
    new_parsed_address(
      street = "Jl. Sudirman",
      city = "Jakarta Selatan"
    ),
    new_parsed_address(
      street = "Gg. Melati",
      city = "Bandung"
    )
  )

  good_m <- evaluate_address_predictions(gold, good_pred)
  weak_m <- evaluate_address_predictions(gold, weak_pred)

  testthat::expect_equal(good_m@macro_f1, 1.0)
  testthat::expect_equal(good_m@exact_match_share, 1.0)
  testthat::expect_true(passes_a1_promotion_gate(good_m, weak_m))
  testthat::expect_false(passes_a1_promotion_gate(weak_m, good_m))
})

testthat::test_that("end-to-end fixture CRF trains without .rds and serves via shared domain features", {
  regions <- data.frame(
    village = c("Menteng", "Pegangsaan", "Cijagra", "Dago", "Gubeng", "Tegalsari"),
    district = c("Menteng", "Menteng", "Lengkong", "Coblong", "Gubeng", "Tegalsari"),
    city = c(
      "Kota Adm. Jakarta Pusat",
      "Kota Adm. Jakarta Pusat",
      "Kota Bandung",
      "Kota Bandung",
      "Kota Surabaya",
      "Kota Surabaya"
    ),
    province = c("DKI Jakarta", "DKI Jakarta", "Jawa Barat", "Jawa Barat", "Jawa Timur", "Jawa Timur"),
    stringsAsFactors = FALSE
  )
  streets <- c(
    "Jalan Sudirman",
    "Jalan Thamrin",
    "Jalan Asia Afrika",
    "Jalan Braga",
    "Jalan Pemuda",
    "Gang Mawar"
  )

  gaz <- build_gazetteer_from_regions(regions)
  train_recs <- generate_synthetic_addresses(regions, streets, count = 120L, seed = 101L)
  eval_recs <- generate_synthetic_addresses(regions, streets, count = 30L, seed = 202L)

  feat_cols <- address_crf_feature_columns()
  feat_list <- lapply(
    train_recs,
    function(rec) {
      df <- build_crf_token_features(rec$tokens, gaz, doc_id = rec$doc_id)
      df$label <- rec$labels
      return(df)
    }
  )
  train_df <- do.call(rbind, feat_list)
  crf_x <- build_crf_attribute_matrix(train_df, feat_cols)
  testthat::expect_false("label" %in% colnames(crf_x))
  testthat::expect_equal(colnames(crf_x), feat_cols)

  model_root <- tempfile("a1-fixture-model-")
  slot_dir <- file.path(model_root, "address_parser", "live")
  dir.create(slot_dir, recursive = TRUE)
  on.exit(unlink(model_root, recursive = TRUE), add = TRUE)

  crf_file <- file.path(slot_dir, "address.crfsuite")
  crfsuite::crf(
    y = train_df$label,
    x = crf_x,
    group = train_df$doc_id,
    method = "lbfgs",
    file = crf_file,
    options = list(max_iterations = 40L, c1 = 0.1, c2 = 0.1)
  )

  jsonlite::write_json(gaz, file.path(slot_dir, "gazetteer.json"), auto_unbox = TRUE)
  jsonlite::write_json(
    list(
      model_id = "indonesian-address-crf",
      model_version = "1.0.0",
      format = "crfsuite",
      model_file = "address.crfsuite",
      feature_columns = feat_cols,
      commit_sha = "cccccccccccccccccccccccccccccccccccccccc"
    ),
    file.path(slot_dir, "manifest.json"),
    auto_unbox = TRUE
  )

  testthat::expect_equal(length(scan_forbidden_rds_files(model_root)), 0L)
  slot <- load_address_model_slot(model_root, "live")
  testthat::expect_true(slot$is_ready())

  crf_preds <- lapply(eval_recs, function(rec) slot$parse_tokens(rec$tokens)$parsed)
  gold_addrs <- lapply(eval_recs, function(rec) rec$gold)
  metrics <- evaluate_address_predictions(gold_addrs, crf_preds)

  testthat::expect_gt(metrics@macro_f1, 0.85)
})
