testthat::test_that("product model loaders reject .rds and serve LightGBM text models over SPIFFE mTLS", {
  source(file.path(insight_repo_root, "training", "a2_a3_abo", "abo_parser.R"), local = FALSE)
  source(file.path(insight_repo_root, "training", "a2_a3_abo", "train_a2_a3_kaggle.R"), local = FALSE)

  pki_root <- file.path(insight_repo_root, "tests", "fixtures", "pki")
  contracts_dir <- file.path(insight_repo_root, ".contracts", "proto")
  work_dir <- tempfile("product-grpc-")
  dir.create(work_dir, recursive = TRUE)
  on.exit(unlink(work_dir, recursive = TRUE), add = TRUE)

  bad_dir <- file.path(work_dir, "bad_rds")
  dir.create(bad_dir, recursive = TRUE)
  writeLines("forbidden", file.path(bad_dir, "evil.rds"))
  testthat::expect_error(load_weight_model_slot(bad_dir, "live"), "forbidden \\.rds")
  testthat::expect_error(load_category_model_slot(bad_dir, "live"), "forbidden \\.rds")

  export_dir <- file.path(work_dir, "export")
  dir.create(export_dir, recursive = TRUE)
  slugs <- kinetix_category_catalog()$slug
  n_rows <- 96L
  cat_vec <- rep(slugs, length.out = n_rows)
  base_g <- c(250, 900, 120, 400, 8000, 650, 500, 220, 1100, 2500, 350, 700)
  names(base_g) <- slugs
  titles <- vapply(
    seq_len(n_rows),
    function(i) {
      return(sprintf("%s item %d %dg", cat_vec[[i]], i, as.integer(base_g[[cat_vec[[i]]]])))
    },
    ""
  )
  abo_df <- data.frame(
    item_id = sprintf("ITEM-%03d", seq_len(n_rows)),
    title = titles,
    description = paste("description for", cat_vec),
    brand = sprintf("Brand%d", (seq_len(n_rows) %% 24L) + 1L),
    product_type = toupper(cat_vec),
    category_slug = cat_vec,
    weight_grams = unname(base_g[cat_vec]),
    length_mm = rep(180.0, n_rows),
    width_mm = rep(120.0, n_rows),
    height_mm = rep(90.0, n_rows),
    stringsAsFactors = FALSE
  )
  empty_off <- data.frame(
    code = character(0),
    title = character(0),
    quantity = character(0),
    title_with_qty = character(0),
    category_slug = character(0),
    weight_grams = numeric(0),
    stringsAsFactors = FALSE
  )

  run_a2_a3_training_pipeline(
    abo_df = abo_df,
    off_id_df = empty_off,
    export_dir = export_dir,
    n_buckets_a2 = 128L,
    n_buckets_a3 = 128L,
    nrounds_a2 = 15L,
    nrounds_a3 = 15L,
    nthreads = 1L,
    seed = 7L,
    dataset_writer = function(df, out_dir, name) {
      return(file.path(out_dir, paste0(name, ".skip")))
    }
  )

  model_dir <- file.path(work_dir, "models")
  a2_live <- file.path(model_dir, "shipping_weight", "live")
  a3_live <- file.path(model_dir, "category_suggest", "live")
  dir.create(a2_live, recursive = TRUE)
  dir.create(a3_live, recursive = TRUE)

  for (fn in c("weight_q10.txt", "weight_q50.txt", "weight_q90.txt", "manifest.json")) {
    file.copy(file.path(export_dir, "a2_weight_model", fn), file.path(a2_live, fn))
  }
  a2_m <- readLines(file.path(a2_live, "manifest.json"), warn = FALSE)
  a2_m <- gsub("0000000000000000000000000000000000000000", strrep("a", 40L), a2_m)
  writeLines(a2_m, file.path(a2_live, "manifest.json"))

  for (fn in c("category_lgb.txt", "manifest.json")) {
    file.copy(file.path(export_dir, "a3_category_model", fn), file.path(a3_live, fn))
  }
  a3_m <- readLines(file.path(a3_live, "manifest.json"), warn = FALSE)
  a3_m <- gsub("0000000000000000000000000000000000000000", strrep("b", 40L), a3_m)
  writeLines(a3_m, file.path(a3_live, "manifest.json"))

  log_file <- tempfile("product-grpc-log-")
  log_con <- file(log_file, open = "wt")
  cleanup_log <- function() {
    close(log_con)
    unlink(log_file)
    return(invisible(TRUE))
  }
  on.exit(cleanup_log(), add = TRUE)

  allow_spec <- paste(
    "identity@insight.v1.InsightService/ParseAddress",
    "catalog@insight.v1.InsightService/EstimateShippingWeight",
    "catalog@insight.v1.InsightService/SuggestCategory",
    sep = ","
  )
  cfg <- new_service_config(
    service_version = "0.2.0-test",
    grpc_host = "127.0.0.1",
    grpc_port = 0L,
    http_host = "127.0.0.1",
    http_port = 8016L,
    log_level = "info",
    pki_dir = file.path(pki_root, "insight"),
    trust_domains = c("kinetix.local"),
    allow_list = parse_allow_list(allow_spec),
    model_dir = model_dir,
    contracts_proto_dir = contracts_dir,
    shutdown_grace_seconds = 5L
  )

  metrics <- new_metrics_registry(
    service_name = "kinetix-insight-service",
    service_version = "0.2.0-test",
    grpc_methods = insight_rpc_methods
  )
  logger <- new_json_logger(min_level = "info", sink_con = log_con)
  unready_prod <- new_product_scoring_service()

  rt <- start_insight_grpc_server(
    config = cfg,
    scoring_service = new_address_scoring_service(live_model_port = new_unready_address_model_fake()),
    metrics_registry = metrics,
    logger = logger,
    contracts_proto_dir = contracts_dir,
    product_service = unready_prod
  )
  on.exit(stop_insight_grpc_server(rt), add = TRUE)

  insight_svc <- rgrpc::grpc_service("insight.v1.ParseAddressRequest", "InsightService")
  weight_method <- rgrpc::grpc_method(insight_svc, "EstimateShippingWeight")
  cat_method <- rgrpc::grpc_method(insight_svc, "SuggestCategory")

  cl_catalog <- make_grpc_test_client(rt$port, pki_root, "catalog")
  cl_identity <- make_grpc_test_client(rt$port, pki_root, "identity")
  cleanup_clients <- function() {
    rgrpc::grpc_close(cl_identity)
    rgrpc::grpc_close(cl_catalog)
    return(invisible(TRUE))
  }
  on.exit(cleanup_clients(), add = TRUE)

  w_req <- RProtoBuf::new(
    RProtoBuf::P("insight.v1.EstimateShippingWeightRequest"),
    title = "grocery-beverages item 5 500g",
    description = "description for grocery-beverages",
    category_slug = "grocery-beverages",
    length_mm = 180L,
    width_mm = 120L,
    height_mm = 90L
  )

  ev_unscored_w <- await_unary_with_runtime(
    rt,
    rgrpc::grpc_call(cl_catalog, weight_method, w_req, deadline_ms = 3000)
  )
  testthat::expect_equal(ev_unscored_w$status_name, "OK")
  testthat::expect_equal(as.integer(ev_unscored_w$response_message$outcome), 2L)
  testthat::expect_equal(as.integer(ev_unscored_w$response_message$unscored_reason), 1L)

  ev_denied <- await_unary_with_runtime(
    rt,
    rgrpc::grpc_call(cl_identity, weight_method, w_req, deadline_ms = 3000)
  )
  testthat::expect_equal(ev_denied$status_name, "PERMISSION_DENIED")

  w_port <- load_weight_model_slot(model_dir, "live")
  c_port <- load_category_model_slot(model_dir, "live")
  testthat::expect_true(w_port$is_ready())
  testthat::expect_true(c_port$is_ready())
  rt$product_service <- new_product_scoring_service(weight_live_port = w_port, cat_live_port = c_port)

  ev_scored_w <- await_unary_with_runtime(
    rt,
    rgrpc::grpc_call(cl_catalog, weight_method, w_req, deadline_ms = 3000)
  )
  testthat::expect_equal(ev_scored_w$status_name, "OK")
  testthat::expect_equal(as.integer(ev_scored_w$response_message$outcome), 1L)
  testthat::expect_equal(as.character(ev_scored_w$response_message$model_id), "kinetix-shipping-weight-lgb")
  est <- ev_scored_w$response_message$estimate
  testthat::expect_true(as.integer(est$lower_grams) >= 1L)
  testthat::expect_true(as.integer(est$median_grams) >= as.integer(est$lower_grams))
  testthat::expect_true(as.integer(est$upper_grams) >= as.integer(est$median_grams))
  testthat::expect_true(as.double(ev_scored_w$response_message$confidence) > 0.0)

  empty_w_req <- RProtoBuf::new(
    RProtoBuf::P("insight.v1.EstimateShippingWeightRequest"),
    title = "   ",
    description = ""
  )
  ev_empty_w <- await_unary_with_runtime(
    rt,
    rgrpc::grpc_call(cl_catalog, weight_method, empty_w_req, deadline_ms = 3000)
  )
  testthat::expect_equal(ev_empty_w$status_name, "OK")
  testthat::expect_equal(as.integer(ev_empty_w$response_message$outcome), 2L)
  testthat::expect_equal(as.integer(ev_empty_w$response_message$unscored_reason), 2L)

  c_req <- RProtoBuf::new(
    RProtoBuf::P("insight.v1.SuggestCategoryRequest"),
    title = "footwear item 2 900g",
    description = "description for footwear",
    length_mm = 180L,
    width_mm = 120L,
    height_mm = 90L,
    top_k = 3L
  )
  ev_scored_c <- await_unary_with_runtime(
    rt,
    rgrpc::grpc_call(cl_catalog, cat_method, c_req, deadline_ms = 3000)
  )
  testthat::expect_equal(ev_scored_c$status_name, "OK")
  testthat::expect_equal(as.integer(ev_scored_c$response_message$outcome), 1L)
  testthat::expect_equal(as.character(ev_scored_c$response_message$model_id), "kinetix-category-suggest-lgb")
  testthat::expect_equal(length(ev_scored_c$response_message$suggestions), 3L)
  first_cand <- ev_scored_c$response_message$suggestions[[1L]]
  testthat::expect_true(nzchar(as.character(first_cand$category_slug)))
  testthat::expect_true(as.double(first_cand$probability) > 0.0)
})
