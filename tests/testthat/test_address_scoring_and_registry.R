testthat::test_that("score_address returns explicit UNSCORED when model is unavailable or input is blank", {
  svc_unready <- new_address_scoring_service(
    live_model_port = new_unready_address_model_fake()
  )

  res_unready <- score_address(svc_unready, "jln mawar no 12 menteng jakpus")
  testthat::expect_equal(res_unready$outcome$name, "UNSCORED")
  testthat::expect_equal(res_unready$unscored_reason$name, "MODEL_UNAVAILABLE")
  testthat::expect_equal(res_unready$model_id, "")
  testthat::expect_null(res_unready$parsed)

  svc_ready <- new_address_scoring_service(
    live_model_port = new_ready_address_model_fake(),
    shadow_model_port = new_ready_address_model_fake(
      model_id = "indonesian-address-crf-candidate",
      model_version = "1.1.0"
    )
  )

  res_empty <- score_address(svc_ready, "   \t  ")
  testthat::expect_equal(res_empty$outcome$name, "UNSCORED")
  testthat::expect_equal(res_empty$unscored_reason$name, "EMPTY_INPUT")

  res_ok <- score_address(svc_ready, "jln mawar no 12 rt 3 rw 5 menteng jakpus")
  testthat::expect_equal(res_ok$outcome$name, "SCORED")
  testthat::expect_equal(res_ok$model_id, "indonesian-address-crf")
  testthat::expect_equal(res_ok$model_version, "1.0.0")
  testthat::expect_equal(res_ok$parsed$street, "Jl. Mawar")

  sh_ok <- shadow_score_address(svc_ready, "jln mawar no 12")
  testthat::expect_equal(sh_ok$model_version, "1.1.0")
})

testthat::test_that("directory_model_store loads gazetteer and crfsuite models and rejects .rds", {
  model_dir <- tempfile("registry-store-")
  live_dir <- file.path(model_dir, "address_parser", "live")
  shadow_dir <- file.path(model_dir, "address_parser", "shadow")
  dir.create(live_dir, recursive = TRUE)
  dir.create(shadow_dir, recursive = TRUE)
  on.exit(unlink(model_dir, recursive = TRUE), add = TRUE)

  empty_slot <- load_address_model_slot(model_dir, "live")
  testthat::expect_false(empty_slot$is_ready())

  gaz_data <- list(
    villages = c("menteng", "gambir"),
    districts = c("menteng"),
    cities = c("jakpus", "bandung"),
    provinces = c("jakarta")
  )

  jsonlite::write_json(
    gaz_data,
    file.path(live_dir, "gazetteer.json"),
    auto_unbox = TRUE
  )
  jsonlite::write_json(
    list(
      model_id = "address-gazetteer-baseline",
      model_version = "0.1.0",
      format = "gazetteer",
      commit_sha = "aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa"
    ),
    file.path(live_dir, "manifest.json"),
    auto_unbox = TRUE
  )

  gaz_slot <- load_address_model_slot(model_dir, "live")
  testthat::expect_true(gaz_slot$is_ready())
  gaz_out <- gaz_slot$parse_tokens(tokenize_address("jln mawar no 12 rt 3 rw 5 menteng jakpus 10310"))
  testthat::expect_equal(gaz_out$parsed$street, "Jl. Mawar")
  testthat::expect_equal(gaz_out$parsed$number, "12")
  testthat::expect_equal(gaz_out$parsed$rt, "003")
  testthat::expect_equal(gaz_out$parsed$rw, "005")
  testthat::expect_equal(gaz_out$parsed$city, "Jakarta Pusat")
  testthat::expect_equal(gaz_out$parsed$postal_code, "10310")

  train_tokens <- c("jln", "mawar", "no", "12", "menteng", "jakpus")
  train_labels <- c("B-STREET", "I-STREET", "O", "B-NUMBER", "B-VILLAGE", "B-CITY")
  feat_df <- build_crf_token_features(train_tokens, gaz_data)
  feat_cols <- address_crf_feature_columns()
  crf_train <- crfsuite::crf_cbind_attributes(feat_df, terms = feat_cols, by = "doc_id")
  crf_path <- file.path(shadow_dir, "address.crfsuite")
  crfsuite::crf(
    y = train_labels,
    x = crf_train,
    group = crf_train$doc_id,
    method = "lbfgs",
    file = crf_path,
    options = list(max_iterations = 25L)
  )

  jsonlite::write_json(gaz_data, file.path(shadow_dir, "gazetteer.json"), auto_unbox = TRUE)
  jsonlite::write_json(
    list(
      model_id = "indonesian-address-crf",
      model_version = "1.0.0",
      format = "crfsuite",
      model_file = "address.crfsuite",
      feature_columns = feat_cols,
      commit_sha = "bbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbb"
    ),
    file.path(shadow_dir, "manifest.json"),
    auto_unbox = TRUE
  )

  crf_slot <- load_address_model_slot(model_dir, "shadow")
  testthat::expect_true(crf_slot$is_ready())
  crf_out <- crf_slot$parse_tokens(train_tokens)
  testthat::expect_equal(crf_out$parsed$street, "Jl. Mawar")
  testthat::expect_equal(crf_out$parsed$number, "12")
  testthat::expect_equal(crf_out$parsed$village, "Menteng")
  testthat::expect_equal(crf_out$parsed$city, "Jakarta Pusat")
  testthat::expect_true(is.finite(crf_out$confidence) && crf_out$confidence > 0.0)
})
