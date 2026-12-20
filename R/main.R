source("R/bootstrap.R", local = FALSE, encoding = "UTF-8")

run_service_main <- function() {
  load_service_sources(".")
  cfg <- require_service_config(Sys.getenv())
  logger <- new_json_logger(min_level = cfg@log_level)

  live_slot <- load_address_model_slot(cfg@model_dir, "live")
  shadow_slot <- load_address_model_slot(cfg@model_dir, "shadow")
  scoring_service <- new_address_scoring_service(
    live_model_port = live_slot,
    shadow_model_port = shadow_slot
  )

  weight_live_slot <- load_weight_model_slot(cfg@model_dir, "live")
  weight_shadow_slot <- load_weight_model_slot(cfg@model_dir, "shadow")
  cat_live_slot <- load_category_model_slot(cfg@model_dir, "live")
  cat_shadow_slot <- load_category_model_slot(cfg@model_dir, "shadow")
  product_service <- new_product_scoring_service(
    weight_live_port = weight_live_slot,
    weight_shadow_port = weight_shadow_slot,
    cat_live_port = cat_live_slot,
    cat_shadow_port = cat_shadow_slot
  )

  emotion_live_slot <- load_emotion_model_slot(cfg@model_dir, "live")
  emotion_shadow_slot <- load_emotion_model_slot(cfg@model_dir, "shadow")
  emotion_service <- new_emotion_scoring_service(
    live_model_port = emotion_live_slot,
    shadow_model_port = emotion_shadow_slot
  )

  demand_live_slot <- load_demand_model_slot(cfg@model_dir, "live")
  demand_shadow_slot <- load_demand_model_slot(cfg@model_dir, "shadow")
  demand_service <- new_demand_scoring_service(
    live_model_port = demand_live_slot,
    shadow_model_port = demand_shadow_slot
  )

  metrics <- new_metrics_registry(
    service_name = "kinetix-insight-service",
    service_version = cfg@service_version,
    grpc_methods = insight_rpc_methods
  )

  grpc_rt <- start_insight_grpc_server(
    config = cfg,
    scoring_service = scoring_service,
    metrics_registry = metrics,
    logger = logger,
    contracts_proto_dir = cfg@contracts_proto_dir,
    product_service = product_service,
    emotion_service = emotion_service,
    demand_service = demand_service
  )

  http_srv <- start_observability_server(
    host = cfg@http_host,
    port = cfg@http_port,
    metrics_registry = metrics,
    readiness_fn = function() {
      return(!isTRUE(grpc_rt$state$draining) && dir.exists(cfg@model_dir))
    }
  )

  shutdown_all <- function() {
    stop_observability_server(http_srv)
    stop_insight_grpc_server(grpc_rt)
    return(invisible(TRUE))
  }
  on.exit(shutdown_all(), add = TRUE)

  log_event(
    logger,
    "info",
    "kinetix-insight-service started",
    fields = list(
      version = cfg@service_version,
      grpc_port = grpc_rt$port,
      http_port = cfg@http_port,
      live_model_ready = live_slot$is_ready(),
      weight_model_ready = weight_live_slot$is_ready(),
      category_model_ready = cat_live_slot$is_ready(),
      emotion_model_ready = emotion_live_slot$is_ready(),
      demand_model_ready = demand_live_slot$is_ready(),
      allowed_peers = allow_list_peers(cfg@allow_list)
    )
  )

  serve_forever <- function() {
    repeat {
      poll_insight_grpc_once(grpc_rt, timeout_ms = 25L)
      httpuv::service(timeoutMs = NA_integer_)
    }
    return(invisible(TRUE))
  }

  tryCatch(
    serve_forever(),
    interrupt = function(e) {
      log_event(logger, "info", "received interrupt signal; shutting down")
      return(invisible(FALSE))
    }
  )

  return(invisible(TRUE))
}

if (sys.nframe() == 0L) {
  run_service_main()
}
