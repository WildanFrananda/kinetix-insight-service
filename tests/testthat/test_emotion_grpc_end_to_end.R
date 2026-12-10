testthat::test_that("emotion model loader rejects .rds and serves glmnet JSON over SPIFFE mTLS", {
  pki_root <- file.path(insight_repo_root, "tests", "fixtures", "pki")
  contracts_dir <- file.path(insight_repo_root, ".contracts", "proto")
  work_dir <- tempfile("emotion-grpc-")
  dir.create(work_dir, recursive = TRUE)
  on.exit(unlink(work_dir, recursive = TRUE), add = TRUE)

  bad_dir <- file.path(work_dir, "bad_rds")
  dir.create(bad_dir, recursive = TRUE)
  writeLines("forbidden", file.path(bad_dir, "evil.rds"))
  testthat::expect_error(load_emotion_model_slot(bad_dir, "live"), "forbidden \\.rds")

  model_dir <- file.path(work_dir, "models")
  em_live <- file.path(model_dir, "review_emotion", "live")
  dir.create(em_live, recursive = TRUE)

  classes <- review_emotion_labels()
  artifact <- list(
    format = "glmnet_linear_json",
    classes = classes,
    terms = c("w:bagus", "w:kecewa", "w:takut", "w:cinta", "w:sedih"),
    idf = c(1.5, 1.5, 1.5, 1.5, 1.5),
    intercepts = c(0.0, 0.0, 0.0, 0.0, 0.0),
    weights = list(
      c(0.0, 4.0, 0.0, 0.0, 0.0),
      c(0.0, 0.0, 4.0, 0.0, 0.0),
      c(4.0, 0.0, 0.0, 0.0, 0.0),
      c(0.0, 0.0, 0.0, 4.0, 0.0),
      c(0.0, 0.0, 0.0, 0.0, 4.0)
    )
  )
  jsonlite::write_json(artifact, file.path(em_live, "glmnet_emotion.json"), auto_unbox = TRUE)

  manifest <- list(
    model_id = "indonesian-review-emotion-glmnet",
    model_version = "1.0.0",
    format = "glmnet_linear_json",
    model_file = "glmnet_emotion.json",
    classes = classes,
    commit_sha = strrep("c", 40L)
  )
  jsonlite::write_json(manifest, file.path(em_live, "manifest.json"), auto_unbox = TRUE)

  log_file <- tempfile("emotion-grpc-log-")
  log_con <- file(log_file, open = "wt")
  cleanup_log <- function() {
    close(log_con)
    unlink(log_file)
    return(invisible(TRUE))
  }
  on.exit(cleanup_log(), add = TRUE)

  allow_spec <- paste(
    "identity@insight.v1.InsightService/ParseAddress",
    "review@insight.v1.InsightService/ClassifyReviewEmotion",
    sep = ","
  )
  cfg <- new_service_config(
    service_version = "0.3.0-test",
    grpc_host = "127.0.0.1",
    grpc_port = 0L,
    http_host = "127.0.0.1",
    http_port = 8017L,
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
    service_version = "0.3.0-test",
    grpc_methods = insight_rpc_methods
  )
  logger <- new_json_logger(min_level = "info", sink_con = log_con)

  rt <- start_insight_grpc_server(
    config = cfg,
    scoring_service = new_address_scoring_service(live_model_port = new_unready_address_model_fake()),
    metrics_registry = metrics,
    logger = logger,
    contracts_proto_dir = contracts_dir,
    emotion_service = new_emotion_scoring_service()
  )
  on.exit(stop_insight_grpc_server(rt), add = TRUE)

  insight_svc <- rgrpc::grpc_service("insight.v1.ParseAddressRequest", "InsightService")
  emotion_method <- rgrpc::grpc_method(insight_svc, "ClassifyReviewEmotion")

  cl_review <- make_grpc_test_client(rt$port, pki_root, "review")
  cl_identity <- make_grpc_test_client(rt$port, pki_root, "identity")
  cleanup_clients <- function() {
    rgrpc::grpc_close(cl_identity)
    rgrpc::grpc_close(cl_review)
    return(invisible(TRUE))
  }
  on.exit(cleanup_clients(), add = TRUE)

  e_req <- RProtoBuf::new(
    RProtoBuf::P("insight.v1.ClassifyReviewEmotionRequest"),
    review_text = "Barang bagus sekali puas belanja"
  )

  ev_unscored <- await_unary_with_runtime(
    rt,
    rgrpc::grpc_call(cl_review, emotion_method, e_req, deadline_ms = 3000)
  )
  testthat::expect_equal(ev_unscored$status_name, "OK")
  testthat::expect_equal(as.integer(ev_unscored$response_message$outcome), 2L)
  testthat::expect_equal(as.integer(ev_unscored$response_message$unscored_reason), 1L)

  ev_denied <- await_unary_with_runtime(
    rt,
    rgrpc::grpc_call(cl_identity, emotion_method, e_req, deadline_ms = 3000)
  )
  testthat::expect_equal(ev_denied$status_name, "PERMISSION_DENIED")

  em_port <- load_emotion_model_slot(model_dir, "live")
  testthat::expect_true(em_port$is_ready())
  rt$emotion_service <- new_emotion_scoring_service(live_model_port = em_port)

  ev_scored <- await_unary_with_runtime(
    rt,
    rgrpc::grpc_call(cl_review, emotion_method, e_req, deadline_ms = 3000)
  )
  testthat::expect_equal(ev_scored$status_name, "OK")
  testthat::expect_equal(as.integer(ev_scored$response_message$outcome), 1L)
  testthat::expect_equal(
    as.character(ev_scored$response_message$model_id),
    "indonesian-review-emotion-glmnet"
  )
  testthat::expect_equal(as.character(ev_scored$response_message$top_emotion), "happy")
  testthat::expect_equal(as.character(ev_scored$response_message$sentiment), "positive")
  testthat::expect_true(as.double(ev_scored$response_message$confidence) > 0.5)
  testthat::expect_equal(length(ev_scored$response_message$scores), 5L)

  neg_req <- RProtoBuf::new(
    RProtoBuf::P("insight.v1.ClassifyReviewEmotionRequest"),
    review_text = "Kecewa barang rusak parah"
  )
  ev_neg <- await_unary_with_runtime(
    rt,
    rgrpc::grpc_call(cl_review, emotion_method, neg_req, deadline_ms = 3000)
  )
  testthat::expect_equal(ev_neg$status_name, "OK")
  testthat::expect_equal(as.character(ev_neg$response_message$top_emotion), "anger")
  testthat::expect_equal(as.character(ev_neg$response_message$sentiment), "negative")

  empty_req <- RProtoBuf::new(
    RProtoBuf::P("insight.v1.ClassifyReviewEmotionRequest"),
    review_text = "   "
  )
  ev_empty <- await_unary_with_runtime(
    rt,
    rgrpc::grpc_call(cl_review, emotion_method, empty_req, deadline_ms = 3000)
  )
  testthat::expect_equal(ev_empty$status_name, "OK")
  testthat::expect_equal(as.integer(ev_empty$response_message$outcome), 2L)
  testthat::expect_equal(as.integer(ev_empty$response_message$unscored_reason), 2L)
})
