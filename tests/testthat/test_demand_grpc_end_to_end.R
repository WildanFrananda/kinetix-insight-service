testthat::test_that("demand model loader rejects .rds and serves LightGBM text quantiles over SPIFFE mTLS", {
  pki_root <- file.path(insight_repo_root, "tests", "fixtures", "pki")
  contracts_dir <- file.path(insight_repo_root, ".contracts", "proto")
  work_dir <- tempfile("demand-grpc-")
  dir.create(work_dir, recursive = TRUE)
  on.exit(unlink(work_dir, recursive = TRUE), add = TRUE)

  bad_dir <- file.path(work_dir, "bad_rds")
  dir.create(bad_dir, recursive = TRUE)
  writeLines("forbidden", file.path(bad_dir, "evil.rds"))
  testthat::expect_error(load_demand_model_slot(bad_dir, "live"), "forbidden \\.rds")

  model_dir <- file.path(work_dir, "models")
  dem_live <- file.path(model_dir, "demand_forecast", "live")
  dir.create(dem_live, recursive = TRUE)

  set.seed(20261216L)
  n_rows <- 120L
  x_list <- vector("list", n_rows)
  y_vec <- numeric(n_rows)
  for (i in seq_len(n_rows)) {
    base_lvl <- 2.0 + as.double((i %% 6L)) * 1.5
    hist <- pmax(0.0, base_lvl + stats::rnorm(28L, 0.0, 0.4))
    is_flash <- (i %% 5L) == 0L
    f_date <- format(as.Date("2026-06-01") + i, "%Y-%m-%d")
    x_list[[i]] <- build_demand_feature_row(
      history_units = hist,
      forecast_date = f_date,
      category_slug = "electronics",
      unit_price_idr = 450000.0,
      discount_rate = if (is_flash) 0.25 else 0.0,
      is_flash_sale = is_flash,
      horizon_day = 1L
    )[1L, ]
    y_vec[[i]] <- max(0.0, base_lvl * (if (is_flash) 1.8 else 1.0) + stats::rnorm(1L, 0.0, 0.3))
  }
  x_train <- do.call(rbind, x_list)
  colnames(x_train) <- demand_feature_names()

  train_tiny_q <- function(alpha) {
    dtrain <- lightgbm::lgb.Dataset(data = x_train, label = log1p(y_vec))
    return(
      lightgbm::lgb.train(
        params = list(
          objective = "quantile",
          alpha = alpha,
          learning_rate = 0.1,
          num_leaves = 7L,
          min_data_in_leaf = 5L,
          verbose = -1L,
          num_threads = 1L
        ),
        data = dtrain,
        nrounds = 20L,
        verbose = -1L
      )
    )
  }

  lightgbm::lgb.save(train_tiny_q(0.10), file.path(dem_live, "demand_q10.txt"))
  lightgbm::lgb.save(train_tiny_q(0.50), file.path(dem_live, "demand_q50.txt"))
  lightgbm::lgb.save(train_tiny_q(0.90), file.path(dem_live, "demand_q90.txt"))

  manifest <- list(
    model_id = "kinetix-demand-forecast-lgb",
    model_version = "1.0.0-synthetic",
    format = "lightgbm_text",
    commit_sha = strrep("d", 40L),
    model_files = list(
      q10 = "demand_q10.txt",
      q50 = "demand_q50.txt",
      q90 = "demand_q90.txt"
    )
  )
  jsonlite::write_json(manifest, file.path(dem_live, "manifest.json"), auto_unbox = TRUE)

  log_file <- tempfile("demand-grpc-log-")
  log_con <- file(log_file, open = "wt")
  cleanup_log <- function() {
    close(log_con)
    unlink(log_file)
    return(invisible(TRUE))
  }
  on.exit(cleanup_log(), add = TRUE)

  allow_spec <- paste(
    "warehouse@insight.v1.InsightService/ForecastDemand",
    "identity@insight.v1.InsightService/ParseAddress",
    sep = ","
  )
  cfg <- new_service_config(
    service_version = "0.4.0-test",
    grpc_host = "127.0.0.1",
    grpc_port = 0L,
    http_host = "127.0.0.1",
    http_port = 8018L,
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
    service_version = "0.4.0-test",
    grpc_methods = insight_rpc_methods
  )
  logger <- new_json_logger(min_level = "info", sink_con = log_con)
  dem_slot <- load_demand_model_slot(model_dir, "live")
  dem_svc <- new_demand_scoring_service(live_model_port = dem_slot)

  rt <- start_insight_grpc_server(
    config = cfg,
    scoring_service = new_address_scoring_service(live_model_port = new_unready_address_model_fake()),
    metrics_registry = metrics,
    logger = logger,
    contracts_proto_dir = contracts_dir,
    demand_service = dem_svc
  )
  on.exit(stop_insight_grpc_server(rt), add = TRUE)

  insight_svc <- rgrpc::grpc_service("insight.v1.ParseAddressRequest", "InsightService")
  demand_method <- rgrpc::grpc_method(insight_svc, "ForecastDemand")

  cl_warehouse <- make_grpc_test_client(rt$port, pki_root, "warehouse")
  cl_identity <- make_grpc_test_client(rt$port, pki_root, "identity")
  cleanup_clients <- function() {
    rgrpc::grpc_close(cl_identity)
    rgrpc::grpc_close(cl_warehouse)
    return(invisible(TRUE))
  }
  on.exit(cleanup_clients(), add = TRUE)

  price_msg <- RProtoBuf::new(
    RProtoBuf::P("common.v1.Money"),
    amount_minor = 45000000L,
    currency = "IDR"
  )
  d_req <- RProtoBuf::new(
    RProtoBuf::P("insight.v1.ForecastDemandRequest"),
    sku = "KXS-03-00001",
    category_slug = "electronics",
    horizon_days = 7L,
    recent_daily_units = rep(5.0, 28L),
    unit_price = price_msg,
    planned_discount_rate = 0.20,
    start_date = "2026-11-11",
    is_flash_sale_planned = TRUE
  )

  ev_ok <- await_unary_with_runtime(
    rt,
    rgrpc::grpc_call(cl_warehouse, demand_method, d_req, deadline_ms = 3000)
  )
  testthat::expect_equal(ev_ok$status_name, "OK")
  testthat::expect_equal(as.integer(ev_ok$response_message$outcome), 1L)
  testthat::expect_equal(as.character(ev_ok$response_message$model_id), "kinetix-demand-forecast-lgb")
  testthat::expect_equal(length(ev_ok$response_message$forecasts), 7L)

  first_pt <- ev_ok$response_message$forecasts[[1L]]
  testthat::expect_equal(as.integer(first_pt$day_offset), 1L)
  testthat::expect_equal(as.character(first_pt$forecast_date), "2026-11-11")
  testthat::expect_true(first_pt$lower_units >= 0.0)
  testthat::expect_true(first_pt$median_units >= first_pt$lower_units)
  testthat::expect_true(first_pt$upper_units >= first_pt$median_units)

  ev_denied <- await_unary_with_runtime(
    rt,
    rgrpc::grpc_call(cl_identity, demand_method, d_req, deadline_ms = 3000)
  )
  testthat::expect_equal(ev_denied$status_name, "PERMISSION_DENIED")
})
