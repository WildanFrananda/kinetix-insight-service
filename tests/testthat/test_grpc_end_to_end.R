make_grpc_test_client <- function(port, pki_root, cert_dir_name) {
  leaf_dir <- file.path(pki_root, cert_dir_name)
  creds <- rgrpc::grpc_tls(
    ca_file = file.path(leaf_dir, "ca.pem"),
    cert_file = file.path(leaf_dir, "tls.crt"),
    key_file = file.path(leaf_dir, "tls.key"),
    target_name_override = "localhost"
  )

  return(rgrpc::grpc_client(sprintf("127.0.0.1:%d", port), credentials = creds))
}

await_unary_with_runtime <- function(runtime, call_handle, max_wait_seconds = 5.0) {
  started <- proc.time()[["elapsed"]]
  while (proc.time()[["elapsed"]] - started <= max_wait_seconds) {
    poll_insight_grpc_once(runtime, timeout_ms = 5L)
    evs <- rgrpc::grpc_await(call_handle, timeout_ms = 5L)
    for (ev in evs) {
      if (identical(ev$kind, "unary")) {
        return(ev)
      }
    }
  }

  stop("timed out awaiting unary gRPC completion")
  return(NULL)
}

testthat::test_that("gRPC runtime enforces SPIFFE mTLS, UNSCORED/SCORED, health, reflection, and concurrency", {
  pki_root <- file.path(insight_repo_root, "tests", "fixtures", "pki")
  contracts_dir <- file.path(insight_repo_root, ".contracts", "proto")
  model_dir <- tempfile("grpc-models-")
  dir.create(model_dir, recursive = TRUE)
  on.exit(unlink(model_dir, recursive = TRUE), add = TRUE)

  log_file <- tempfile("grpc-log-")
  log_con <- file(log_file, open = "wt")
  cleanup_log <- function() {
    close(log_con)
    unlink(log_file)
    return(invisible(TRUE))
  }
  on.exit(cleanup_log(), add = TRUE)

  cfg <- new_service_config(
    service_version = "0.1.0-test",
    grpc_host = "127.0.0.1",
    grpc_port = 0L,
    http_host = "127.0.0.1",
    http_port = 8015L,
    log_level = "info",
    pki_dir = file.path(pki_root, "insight"),
    trust_domains = c("kinetix.local"),
    allow_list = parse_allow_list(
      "identity@insight.v1.InsightService/ParseAddress,matching@insight.v1.InsightService/ParseAddress"
    ),
    model_dir = model_dir,
    contracts_proto_dir = contracts_dir,
    shutdown_grace_seconds = 5L
  )

  metrics <- new_metrics_registry(
    service_name = "kinetix-insight-service",
    service_version = "0.1.0-test",
    grpc_methods = insight_rpc_methods
  )
  logger <- new_json_logger(min_level = "info", sink_con = log_con)

  unready_svc <- new_address_scoring_service(live_model_port = new_unready_address_model_fake())
  rt <- start_insight_grpc_server(
    config = cfg,
    scoring_service = unready_svc,
    metrics_registry = metrics,
    logger = logger,
    contracts_proto_dir = contracts_dir
  )
  on.exit(stop_insight_grpc_server(rt), add = TRUE)

  insight_svc <- rgrpc::grpc_service("insight.v1.ParseAddressRequest", "InsightService")
  parse_method <- rgrpc::grpc_method(insight_svc, "ParseAddress")
  health_svc <- rgrpc::grpc_service("grpc.health.v1.HealthCheckRequest", "Health")
  check_method <- rgrpc::grpc_method(health_svc, "Check")
  refl_svc <- rgrpc::grpc_service("grpc.reflection.v1.ServerReflectionRequest", "ServerReflection")
  refl_method <- rgrpc::grpc_method(refl_svc, "ServerReflectionInfo")

  cl_identity <- make_grpc_test_client(rt$port, pki_root, "identity")
  cl_impostor <- make_grpc_test_client(rt$port, pki_root, "impostor")
  cl_cn_only <- make_grpc_test_client(rt$port, pki_root, "cn-only")
  cl_foreign <- make_grpc_test_client(rt$port, pki_root, "foreign-identity")
  cleanup_clients <- function() {
    rgrpc::grpc_close(cl_foreign)
    rgrpc::grpc_close(cl_cn_only)
    rgrpc::grpc_close(cl_impostor)
    rgrpc::grpc_close(cl_identity)
    return(invisible(TRUE))
  }
  on.exit(cleanup_clients(), add = TRUE)

  req_proto <- RProtoBuf::new(
    RProtoBuf::P("insight.v1.ParseAddressRequest"),
    raw_address = "jln mawar no.12 rt3/rw5 menteng jakpus"
  )

  ev_unscored <- await_unary_with_runtime(
    rt,
    rgrpc::grpc_call(cl_identity, parse_method, req_proto, deadline_ms = 3000)
  )
  testthat::expect_equal(ev_unscored$status_name, "OK")
  testthat::expect_equal(as.integer(ev_unscored$response_message$outcome), 2L)
  testthat::expect_equal(as.integer(ev_unscored$response_message$unscored_reason), 1L)

  rt$scoring_service <- new_address_scoring_service(
    live_model_port = new_ready_address_model_fake(),
    shadow_model_port = new_ready_address_model_fake(
      model_id = "indonesian-address-shadow",
      model_version = "2.0.0-rc1"
    )
  )

  ev_scored <- await_unary_with_runtime(
    rt,
    rgrpc::grpc_call(cl_identity, parse_method, req_proto, deadline_ms = 3000)
  )
  testthat::expect_equal(ev_scored$status_name, "OK")
  testthat::expect_equal(as.integer(ev_scored$response_message$outcome), 1L)
  testthat::expect_equal(ev_scored$response_message$model_id, "indonesian-address-crf")
  testthat::expect_equal(ev_scored$response_message$model_version, "1.0.0")
  testthat::expect_equal(ev_scored$response_message$parsed$street, "Jl. Mawar")
  testthat::expect_equal(ev_scored$response_message$parsed$rt, "003")

  ev_imp <- await_unary_with_runtime(
    rt,
    rgrpc::grpc_call(cl_impostor, parse_method, req_proto, deadline_ms = 3000)
  )
  testthat::expect_equal(ev_imp$status_name, "PERMISSION_DENIED")

  ev_cn <- await_unary_with_runtime(
    rt,
    rgrpc::grpc_call(cl_cn_only, parse_method, req_proto, deadline_ms = 3000)
  )
  testthat::expect_equal(ev_cn$status_name, "UNAUTHENTICATED")

  ev_for <- await_unary_with_runtime(
    rt,
    rgrpc::grpc_call(cl_foreign, parse_method, req_proto, deadline_ms = 1000)
  )
  testthat::expect_true(ev_for$status_name %in% c("UNAVAILABLE", "UNAUTHENTICATED"))

  h_req <- RProtoBuf::new(
    RProtoBuf::P("grpc.health.v1.HealthCheckRequest"),
    service = "insight.v1.InsightService"
  )
  ev_health <- await_unary_with_runtime(
    rt,
    rgrpc::grpc_call(cl_identity, check_method, h_req, deadline_ms = 3000)
  )
  testthat::expect_equal(ev_health$status_name, "OK")
  testthat::expect_equal(as.integer(ev_health$response_message$status), 1L)

  h_unknown <- RProtoBuf::new(
    RProtoBuf::P("grpc.health.v1.HealthCheckRequest"),
    service = "other.v1.MissingService"
  )
  ev_h_missing <- await_unary_with_runtime(
    rt,
    rgrpc::grpc_call(cl_identity, check_method, h_unknown, deadline_ms = 3000)
  )
  testthat::expect_equal(ev_h_missing$status_name, "NOT_FOUND")

  r_stream <- rgrpc::grpc_stream(cl_identity, refl_method, deadline_ms = 3000)
  rgrpc::grpc_send(
    r_stream,
    RProtoBuf::new(RProtoBuf::P("grpc.reflection.v1.ServerReflectionRequest"), list_services = "*")
  )
  rgrpc::grpc_send(
    r_stream,
    RProtoBuf::new(
      RProtoBuf::P("grpc.reflection.v1.ServerReflectionRequest"),
      file_containing_symbol = "insight.v1.InsightService"
    )
  )
  rgrpc::grpc_writes_done(r_stream)

  refl_replies <- list()
  refl_done <- NULL
  t_refl <- proc.time()[["elapsed"]]
  repeat {
    poll_insight_grpc_once(rt, timeout_ms = 5L)
    evs <- rgrpc::grpc_await(r_stream, timeout_ms = 5L)
    for (ev in evs) {
      if (identical(ev$kind, "stream_msg")) {
        refl_replies[[length(refl_replies) + 1L]] <- ev$response_message
      } else if (identical(ev$kind, "stream_status")) {
        refl_done <- ev$status_name
      }
    }
    if (!is.null(refl_done)) {
      break
    }
    if (proc.time()[["elapsed"]] - t_refl > 5.0) {
      stop("reflection stream timed out")
    }
  }

  testthat::expect_equal(refl_done, "OK")
  testthat::expect_equal(length(refl_replies), 2L)
  listed <- vapply(
    refl_replies[[1]]$list_services_response$service,
    function(s) {
      return(s$name)
    },
    ""
  )
  testthat::expect_true("insight.v1.InsightService" %in% listed)
  testthat::expect_true(length(refl_replies[[2]]$file_descriptor_response$file_descriptor_proto) == 1L)

  batch_n <- 25L
  calls <- lapply(
    seq_len(batch_n),
    function(i) {
      msg <- RProtoBuf::new(
        RProtoBuf::P("insight.v1.ParseAddressRequest"),
        raw_address = sprintf("jln mawar no %d menteng jakpus", i)
      )
      return(rgrpc::grpc_call(cl_identity, parse_method, msg, deadline_ms = 5000))
    }
  )
  call_ids <- vapply(
    calls,
    function(c) {
      return(c$id)
    },
    numeric(1)
  )
  completed <- logical(batch_n)
  t_batch <- proc.time()[["elapsed"]]
  while (!all(completed)) {
    poll_insight_grpc_once(rt, timeout_ms = 5L)
    for (ev in rgrpc::grpc_poll(cl_identity, max_events = 64L, timeout_ms = 5L)) {
      if (identical(ev$kind, "unary")) {
        idx <- match(ev$id, call_ids)
        testthat::expect_equal(ev$status_name, "OK")
        completed[[idx]] <- TRUE
      }
    }
    if (proc.time()[["elapsed"]] - t_batch > 10.0) {
      stop("concurrent batch timed out")
    }
  }
  testthat::expect_true(all(completed))

  flush(log_con)
  logged_lines <- readLines(log_file, warn = FALSE)
  testthat::expect_true(any(grepl("evaluated shadow address parser model", logged_lines, fixed = TRUE)))
})
