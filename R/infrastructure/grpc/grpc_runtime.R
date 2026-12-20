insight_rpc_methods <- c(
  "/insight.v1.InsightService/ParseAddress",
  "/insight.v1.InsightService/EstimateShippingWeight",
  "/insight.v1.InsightService/SuggestCategory",
  "/insight.v1.InsightService/ClassifyReviewEmotion",
  "/insight.v1.InsightService/ForecastDemand",
  "/grpc.health.v1.Health/Check",
  "/grpc.reflection.v1.ServerReflection/ServerReflectionInfo"
)

load_insight_protos <- function(contracts_proto_dir) {
  if (!dir.exists(contracts_proto_dir)) {
    stop(sprintf("contracts proto directory does not exist: %s", contracts_proto_dir), call. = FALSE)
  }

  RProtoBuf::readProtoFiles2("common/v1/common.proto", protoPath = contracts_proto_dir)
  RProtoBuf::readProtoFiles2("insight/v1/insight.proto", protoPath = contracts_proto_dir)
  RProtoBuf::readProtoFiles2(
    "health.proto",
    protoPath = system.file("proto", "health", package = "rgrpc")
  )
  RProtoBuf::readProtoFiles2(
    "reflection.proto",
    protoPath = system.file("proto", "reflection", package = "rgrpc")
  )

  return(invisible(TRUE))
}

serialize_file_descriptor <- function(anchor_type) {
  fd <- RProtoBuf::fileDescriptor(RProtoBuf::P(anchor_type))
  fd_msg <- methods::as(fd, "Message")
  return(RProtoBuf::serialize(fd_msg, NULL))
}

build_reflection_index <- function() {
  insight_fd <- serialize_file_descriptor("insight.v1.ParseAddressRequest")
  health_fd <- serialize_file_descriptor("grpc.health.v1.HealthCheckRequest")
  refl_fd <- serialize_file_descriptor("grpc.reflection.v1.ServerReflectionRequest")

  by_symbol <- list(
    "insight.v1.InsightService" = insight_fd,
    "insight.v1.InsightService.ParseAddress" = insight_fd,
    "insight.v1.InsightService.EstimateShippingWeight" = insight_fd,
    "insight.v1.InsightService.SuggestCategory" = insight_fd,
    "insight.v1.InsightService.ClassifyReviewEmotion" = insight_fd,
    "insight.v1.InsightService.ForecastDemand" = insight_fd,
    "insight.v1.ParseAddressRequest" = insight_fd,
    "insight.v1.ParseAddressResponse" = insight_fd,
    "insight.v1.ParsedAddress" = insight_fd,
    "insight.v1.EstimateShippingWeightRequest" = insight_fd,
    "insight.v1.EstimateShippingWeightResponse" = insight_fd,
    "insight.v1.ShippingWeightEstimate" = insight_fd,
    "insight.v1.SuggestCategoryRequest" = insight_fd,
    "insight.v1.SuggestCategoryResponse" = insight_fd,
    "insight.v1.CategoryCandidate" = insight_fd,
    "insight.v1.ClassifyReviewEmotionRequest" = insight_fd,
    "insight.v1.ClassifyReviewEmotionResponse" = insight_fd,
    "insight.v1.EmotionScore" = insight_fd,
    "insight.v1.ForecastDemandRequest" = insight_fd,
    "insight.v1.ForecastDemandResponse" = insight_fd,
    "insight.v1.DemandForecastPoint" = insight_fd,
    "insight.v1.ScoringOutcome" = insight_fd,
    "insight.v1.UnscoredReason" = insight_fd,
    "grpc.health.v1.Health" = health_fd,
    "grpc.health.v1.Health.Check" = health_fd,
    "grpc.health.v1.HealthCheckRequest" = health_fd,
    "grpc.health.v1.HealthCheckResponse" = health_fd,
    "grpc.reflection.v1.ServerReflection" = refl_fd
  )

  by_file <- list(
    "insight/v1/insight.proto" = insight_fd,
    "health.proto" = health_fd,
    "reflection.proto" = refl_fd
  )

  return(
    list(
      services = c(
        "insight.v1.InsightService",
        "grpc.health.v1.Health",
        "grpc.reflection.v1.ServerReflection"
      ),
      by_symbol = by_symbol,
      by_file = by_file
    )
  )
}

handle_reflection_message <- function(stream_req, raw_bytes, refl_index) {
  if (length(raw_bytes) == 0L) {
    return(invisible(FALSE))
  }

  rreq <- rgrpc::grpc_decode(raw_bytes, "grpc.reflection.v1.ServerReflectionRequest")

  if (RProtoBuf::has(rreq, "list_services") || nzchar(rreq$list_services)) {
    svc_msgs <- lapply(
      refl_index$services,
      function(nm) {
        return(RProtoBuf::new(RProtoBuf::P("grpc.reflection.v1.ServiceResponse"), name = nm))
      }
    )
    ls_resp <- RProtoBuf::new(
      RProtoBuf::P("grpc.reflection.v1.ListServiceResponse"),
      service = svc_msgs
    )
    out <- RProtoBuf::new(
      RProtoBuf::P("grpc.reflection.v1.ServerReflectionResponse"),
      original_request = rreq,
      list_services_response = ls_resp
    )
    rgrpc::grpc_send(stream_req, out)
    return(invisible(TRUE))
  }

  sym <- as.character(rreq$file_containing_symbol)
  if (nzchar(sym)) {
    clean_sym <- sub("^\\.", "", sym)
    fd_bytes <- refl_index$by_symbol[[clean_sym]]
    if (!is.null(fd_bytes)) {
      fd_resp <- RProtoBuf::new(
        RProtoBuf::P("grpc.reflection.v1.FileDescriptorResponse"),
        file_descriptor_proto = list(fd_bytes)
      )
      out <- RProtoBuf::new(
        RProtoBuf::P("grpc.reflection.v1.ServerReflectionResponse"),
        original_request = rreq,
        file_descriptor_response = fd_resp
      )
      rgrpc::grpc_send(stream_req, out)
      return(invisible(TRUE))
    }

    err_resp <- RProtoBuf::new(
      RProtoBuf::P("grpc.reflection.v1.ErrorResponse"),
      error_code = 5L,
      error_message = sprintf("symbol not found: %s", clean_sym)
    )
    out <- RProtoBuf::new(
      RProtoBuf::P("grpc.reflection.v1.ServerReflectionResponse"),
      original_request = rreq,
      error_response = err_resp
    )
    rgrpc::grpc_send(stream_req, out)
    return(invisible(TRUE))
  }

  fname <- as.character(rreq$file_by_filename)
  if (nzchar(fname)) {
    fd_bytes <- refl_index$by_file[[fname]]
    if (!is.null(fd_bytes)) {
      fd_resp <- RProtoBuf::new(
        RProtoBuf::P("grpc.reflection.v1.FileDescriptorResponse"),
        file_descriptor_proto = list(fd_bytes)
      )
      out <- RProtoBuf::new(
        RProtoBuf::P("grpc.reflection.v1.ServerReflectionResponse"),
        original_request = rreq,
        file_descriptor_response = fd_resp
      )
      rgrpc::grpc_send(stream_req, out)
      return(invisible(TRUE))
    }
  }

  err_resp <- RProtoBuf::new(
    RProtoBuf::P("grpc.reflection.v1.ErrorResponse"),
    error_code = 12L,
    error_message = "unsupported reflection request"
  )
  out <- RProtoBuf::new(
    RProtoBuf::P("grpc.reflection.v1.ServerReflectionResponse"),
    original_request = rreq,
    error_response = err_resp
  )
  rgrpc::grpc_send(stream_req, out)
  return(invisible(TRUE))
}

build_parse_address_proto <- function(result) {
  parsed_msg <- if (!is.null(result@parsed)) {
    p <- result@parsed
    RProtoBuf::new(
      RProtoBuf::P("insight.v1.ParsedAddress"),
      street = p@street,
      number = p@number,
      rt = p@rt,
      rw = p@rw,
      village = p@village,
      district = p@district,
      city = p@city,
      province = p@province,
      postal_code = p@postal_code
    )
  } else {
    NULL
  }

  if (is.null(parsed_msg)) {
    return(
      RProtoBuf::new(
        RProtoBuf::P("insight.v1.ParseAddressResponse"),
        outcome = result@outcome@code,
        unscored_reason = result@unscored_reason@code,
        model_id = result@model_id,
        model_version = result@model_version,
        confidence = result@confidence
      )
    )
  }

  return(
    RProtoBuf::new(
      RProtoBuf::P("insight.v1.ParseAddressResponse"),
      outcome = result@outcome@code,
      unscored_reason = result@unscored_reason@code,
      model_id = result@model_id,
      model_version = result@model_version,
      parsed = parsed_msg,
      confidence = result@confidence
    )
  )
}

build_weight_estimate_proto <- function(result) {
  est_msg <- if (!is.null(result@estimate)) {
    e <- result@estimate
    RProtoBuf::new(
      RProtoBuf::P("insight.v1.ShippingWeightEstimate"),
      lower_grams = as.integer(e@lower_grams),
      median_grams = as.integer(e@median_grams),
      upper_grams = as.integer(e@upper_grams)
    )
  } else {
    NULL
  }

  if (is.null(est_msg)) {
    return(
      RProtoBuf::new(
        RProtoBuf::P("insight.v1.EstimateShippingWeightResponse"),
        outcome = result@outcome@code,
        unscored_reason = result@unscored_reason@code,
        model_id = result@model_id,
        model_version = result@model_version,
        confidence = result@confidence
      )
    )
  }

  return(
    RProtoBuf::new(
      RProtoBuf::P("insight.v1.EstimateShippingWeightResponse"),
      outcome = result@outcome@code,
      unscored_reason = result@unscored_reason@code,
      model_id = result@model_id,
      model_version = result@model_version,
      estimate = est_msg,
      confidence = result@confidence
    )
  )
}

build_category_suggest_proto <- function(result) {
  cand_msgs <- lapply(
    result@suggestions,
    function(c_item) {
      return(
        RProtoBuf::new(
          RProtoBuf::P("insight.v1.CategoryCandidate"),
          category_slug = c_item@category_slug,
          category_name = c_item@category_name,
          probability = c_item@score
        )
      )
    }
  )

  if (length(cand_msgs) == 0L) {
    return(
      RProtoBuf::new(
        RProtoBuf::P("insight.v1.SuggestCategoryResponse"),
        outcome = result@outcome@code,
        unscored_reason = result@unscored_reason@code,
        model_id = result@model_id,
        model_version = result@model_version
      )
    )
  }

  return(
    RProtoBuf::new(
      RProtoBuf::P("insight.v1.SuggestCategoryResponse"),
      outcome = result@outcome@code,
      unscored_reason = result@unscored_reason@code,
      model_id = result@model_id,
      model_version = result@model_version,
      suggestions = cand_msgs
    )
  )
}

build_emotion_classify_proto <- function(result) {
  score_msgs <- lapply(
    result@scores,
    function(s_item) {
      return(
        RProtoBuf::new(
          RProtoBuf::P("insight.v1.EmotionScore"),
          emotion = s_item@emotion,
          probability = s_item@probability
        )
      )
    }
  )

  if (length(score_msgs) == 0L) {
    return(
      RProtoBuf::new(
        RProtoBuf::P("insight.v1.ClassifyReviewEmotionResponse"),
        outcome = result@outcome@code,
        unscored_reason = result@unscored_reason@code,
        model_id = result@model_id,
        model_version = result@model_version,
        top_emotion = result@top_emotion,
        sentiment = result@sentiment,
        confidence = result@confidence
      )
    )
  }

  return(
    RProtoBuf::new(
      RProtoBuf::P("insight.v1.ClassifyReviewEmotionResponse"),
      outcome = result@outcome@code,
      unscored_reason = result@unscored_reason@code,
      model_id = result@model_id,
      model_version = result@model_version,
      top_emotion = result@top_emotion,
      sentiment = result@sentiment,
      confidence = result@confidence,
      scores = score_msgs
    )
  )
}

build_demand_forecast_proto <- function(result) {
  point_msgs <- lapply(
    result@forecasts,
    function(pt) {
      return(
        RProtoBuf::new(
          RProtoBuf::P("insight.v1.DemandForecastPoint"),
          day_offset = pt@day_offset,
          forecast_date = pt@forecast_date,
          lower_units = pt@lower_units,
          median_units = pt@median_units,
          upper_units = pt@upper_units
        )
      )
    }
  )

  if (length(point_msgs) == 0L) {
    return(
      RProtoBuf::new(
        RProtoBuf::P("insight.v1.ForecastDemandResponse"),
        outcome = result@outcome@code,
        unscored_reason = result@unscored_reason@code,
        model_id = result@model_id,
        model_version = result@model_version,
        confidence = result@confidence
      )
    )
  }

  return(
    RProtoBuf::new(
      RProtoBuf::P("insight.v1.ForecastDemandResponse"),
      outcome = result@outcome@code,
      unscored_reason = result@unscored_reason@code,
      model_id = result@model_id,
      model_version = result@model_version,
      forecasts = point_msgs,
      confidence = result@confidence
    )
  )
}

start_insight_grpc_server <- function(
  config,
  scoring_service,
  metrics_registry,
  logger,
  contracts_proto_dir,
  product_service = new_product_scoring_service(),
  emotion_service = new_emotion_scoring_service(),
  demand_service = new_demand_scoring_service()
) {
  load_insight_protos(contracts_proto_dir)
  refl_index <- build_reflection_index()

  tls_creds <- rgrpc::grpc_tls(
    ca_file = file.path(config@pki_dir, "ca.pem"),
    cert_file = file.path(config@pki_dir, "tls.crt"),
    key_file = file.path(config@pki_dir, "tls.key"),
    require_client_cert = TRUE
  )

  bind_addr <- sprintf("%s:%d", config@grpc_host, config@grpc_port)
  server <- rgrpc::grpc_server(
    address = bind_addr,
    credentials = tls_creds,
    accept_window = 32L,
    max_active = 512L,
    min_ping_interval_ms = 5000L
  )

  state <- new.env(parent = emptyenv())
  state$draining <- FALSE
  state$active_streams <- list()

  return(
    list(
      server = server,
      port = rgrpc::grpc_server_port(server),
      config = config,
      scoring_service = scoring_service,
      product_service = product_service,
      emotion_service = emotion_service,
      demand_service = demand_service,
      metrics_registry = metrics_registry,
      logger = logger,
      refl_index = refl_index,
      state = state
    )
  )
}

reply_grpc_error <- function(runtime, req_ev, status_name, message) {
  method <- as.character(req_ev$method)
  if (identical(method, "/grpc.reflection.v1.ServerReflection/ServerReflectionInfo")) {
    rgrpc::grpc_finish(req_ev, status = status_name, message = message)
  } else {
    rgrpc::grpc_reply(req_ev, status = status_name, message = message)
  }

  record_grpc_call(runtime$metrics_registry, method, status_name)
  return(invisible(TRUE))
}

poll_insight_grpc_once <- function(runtime, timeout_ms = 20L) {
  events <- rgrpc::grpc_poll(
    runtime$server,
    max_events = 128L,
    timeout_ms = as.integer(timeout_ms)
  )

  for (ev in events) {
    ev_key <- sprintf("%.0f", as.numeric(ev$id))

    if (identical(ev$type, "request")) {
      caller <- extract_spiffe_service(ev$peer_identity, runtime$config@trust_domains)
      if (!nzchar(caller)) {
        log_event(
          runtime$logger,
          "warn",
          "refused gRPC call without trusted SPIFFE URI SAN",
          fields = list(grpc_method = ev$method)
        )
        reply_grpc_error(runtime, ev, "UNAUTHENTICATED", "a client certificate carrying a SPIFFE id is required")
        next
      }

      if (!caller_permits(runtime$config@allow_list, caller, ev$method)) {
        log_event(
          runtime$logger,
          "warn",
          "refused gRPC call not permitted by allow list",
          fields = list(grpc_method = ev$method, peer = caller)
        )
        reply_grpc_error(
          runtime,
          ev,
          "PERMISSION_DENIED",
          sprintf("service '%s' may not call %s", caller, ev$method)
        )
        next
      }

      if (identical(ev$method, "/insight.v1.InsightService/ParseAddress")) {
        req_msg <- tryCatch(
          rgrpc::grpc_decode(ev$request, "insight.v1.ParseAddressRequest"),
          error = function(e) {
            return(NULL)
          }
        )

        if (is.null(req_msg)) {
          reply_grpc_error(runtime, ev, "INVALID_ARGUMENT", "malformed ParseAddressRequest")
          next
        }

        res <- score_address(runtime$scoring_service, as.character(req_msg$raw_address))
        record_prediction(
          runtime$metrics_registry,
          "address_parser",
          res@outcome@name,
          res@model_version
        )

        shadow_res <- shadow_score_address(runtime$scoring_service, as.character(req_msg$raw_address))
        if (!is.null(shadow_res)) {
          log_event(
            runtime$logger,
            "info",
            "evaluated shadow address parser model",
            fields = list(
              peer = caller,
              shadow_outcome = shadow_res@outcome@name,
              shadow_model_id = shadow_res@model_id,
              shadow_model_version = shadow_res@model_version,
              shadow_confidence = shadow_res@confidence
            )
          )
        }

        proto_out <- build_parse_address_proto(res)
        rgrpc::grpc_reply(ev, proto_out)
        record_grpc_call(runtime$metrics_registry, ev$method, "OK")
        next
      }

      if (identical(ev$method, "/insight.v1.InsightService/EstimateShippingWeight")) {
        req_msg <- tryCatch(
          rgrpc::grpc_decode(ev$request, "insight.v1.EstimateShippingWeightRequest"),
          error = function(e) {
            return(NULL)
          }
        )

        if (is.null(req_msg)) {
          reply_grpc_error(runtime, ev, "INVALID_ARGUMENT", "malformed EstimateShippingWeightRequest")
          next
        }

        res <- score_shipping_weight(
          runtime$product_service,
          title = as.character(req_msg$title),
          description = as.character(req_msg$description),
          category_slug = as.character(req_msg$category_slug),
          length_mm = as.integer(req_msg$length_mm),
          width_mm = as.integer(req_msg$width_mm),
          height_mm = as.integer(req_msg$height_mm)
        )
        record_prediction(
          runtime$metrics_registry,
          "shipping_weight",
          res@outcome@name,
          res@model_version
        )

        shadow_res <- shadow_score_weight(
          runtime$product_service,
          title = as.character(req_msg$title),
          description = as.character(req_msg$description),
          category_slug = as.character(req_msg$category_slug),
          length_mm = as.integer(req_msg$length_mm),
          width_mm = as.integer(req_msg$width_mm),
          height_mm = as.integer(req_msg$height_mm)
        )
        if (!is.null(shadow_res)) {
          log_event(
            runtime$logger,
            "info",
            "evaluated shadow shipping weight model",
            fields = list(
              peer = caller,
              shadow_outcome = shadow_res@outcome@name,
              shadow_model_id = shadow_res@model_id,
              shadow_model_version = shadow_res@model_version,
              shadow_confidence = shadow_res@confidence
            )
          )
        }

        proto_out <- build_weight_estimate_proto(res)
        rgrpc::grpc_reply(ev, proto_out)
        record_grpc_call(runtime$metrics_registry, ev$method, "OK")
        next
      }

      if (identical(ev$method, "/insight.v1.InsightService/SuggestCategory")) {
        req_msg <- tryCatch(
          rgrpc::grpc_decode(ev$request, "insight.v1.SuggestCategoryRequest"),
          error = function(e) {
            return(NULL)
          }
        )

        if (is.null(req_msg)) {
          reply_grpc_error(runtime, ev, "INVALID_ARGUMENT", "malformed SuggestCategoryRequest")
          next
        }

        res <- score_category_suggest(
          runtime$product_service,
          title = as.character(req_msg$title),
          description = as.character(req_msg$description),
          length_mm = as.integer(req_msg$length_mm),
          width_mm = as.integer(req_msg$width_mm),
          height_mm = as.integer(req_msg$height_mm),
          top_k = as.integer(req_msg$top_k)
        )
        record_prediction(
          runtime$metrics_registry,
          "category_suggest",
          res@outcome@name,
          res@model_version
        )

        shadow_res <- shadow_score_category(
          runtime$product_service,
          title = as.character(req_msg$title),
          description = as.character(req_msg$description),
          length_mm = as.integer(req_msg$length_mm),
          width_mm = as.integer(req_msg$width_mm),
          height_mm = as.integer(req_msg$height_mm),
          top_k = as.integer(req_msg$top_k)
        )
        if (!is.null(shadow_res)) {
          log_event(
            runtime$logger,
            "info",
            "evaluated shadow category suggestion model",
            fields = list(
              peer = caller,
              shadow_outcome = shadow_res@outcome@name,
              shadow_model_id = shadow_res@model_id,
              shadow_model_version = shadow_res@model_version
            )
          )
        }

        proto_out <- build_category_suggest_proto(res)
        rgrpc::grpc_reply(ev, proto_out)
        record_grpc_call(runtime$metrics_registry, ev$method, "OK")
        next
      }

      if (identical(ev$method, "/insight.v1.InsightService/ClassifyReviewEmotion")) {
        req_msg <- tryCatch(
          rgrpc::grpc_decode(ev$request, "insight.v1.ClassifyReviewEmotionRequest"),
          error = function(e) {
            return(NULL)
          }
        )

        if (is.null(req_msg)) {
          reply_grpc_error(runtime, ev, "INVALID_ARGUMENT", "malformed ClassifyReviewEmotionRequest")
          next
        }

        res <- score_review_emotion(
          runtime$emotion_service,
          review_text = as.character(req_msg$review_text)
        )
        record_prediction(
          runtime$metrics_registry,
          "review_emotion",
          res@outcome@name,
          res@model_version
        )

        shadow_res <- shadow_score_emotion(
          runtime$emotion_service,
          review_text = as.character(req_msg$review_text)
        )
        if (!is.null(shadow_res)) {
          log_event(
            runtime$logger,
            "info",
            "evaluated shadow review emotion model",
            fields = list(
              peer = caller,
              shadow_outcome = shadow_res@outcome@name,
              shadow_model_id = shadow_res@model_id,
              shadow_model_version = shadow_res@model_version,
              shadow_top_emotion = shadow_res@top_emotion,
              shadow_confidence = shadow_res@confidence
            )
          )
        }

        proto_out <- build_emotion_classify_proto(res)
        rgrpc::grpc_reply(ev, proto_out)
        record_grpc_call(runtime$metrics_registry, ev$method, "OK")
        next
      }

      if (identical(ev$method, "/insight.v1.InsightService/ForecastDemand")) {
        req_msg <- tryCatch(
          rgrpc::grpc_decode(ev$request, "insight.v1.ForecastDemandRequest"),
          error = function(e) {
            return(NULL)
          }
        )

        if (is.null(req_msg)) {
          reply_grpc_error(runtime, ev, "INVALID_ARGUMENT", "malformed ForecastDemandRequest")
          next
        }

        unit_price_idr <- if (RProtoBuf::has(req_msg, "unit_price")) {
          as.double(req_msg$unit_price$amount_minor) / 100.0
        } else {
          0.0
        }

        res <- score_demand_forecast(
          runtime$demand_service,
          sku = as.character(req_msg$sku),
          category_slug = as.character(req_msg$category_slug),
          horizon_days = as.integer(req_msg$horizon_days),
          recent_daily_units = as.double(req_msg$recent_daily_units),
          unit_price_idr = unit_price_idr,
          planned_discount_rate = as.double(req_msg$planned_discount_rate),
          start_date = as.character(req_msg$start_date),
          is_flash_sale_planned = isTRUE(req_msg$is_flash_sale_planned)
        )
        record_prediction(
          runtime$metrics_registry,
          "demand_forecast",
          res@outcome@name,
          res@model_version
        )

        shadow_res <- shadow_score_demand_forecast(
          runtime$demand_service,
          sku = as.character(req_msg$sku),
          category_slug = as.character(req_msg$category_slug),
          horizon_days = as.integer(req_msg$horizon_days),
          recent_daily_units = as.double(req_msg$recent_daily_units),
          unit_price_idr = unit_price_idr,
          planned_discount_rate = as.double(req_msg$planned_discount_rate),
          start_date = as.character(req_msg$start_date),
          is_flash_sale_planned = isTRUE(req_msg$is_flash_sale_planned)
        )
        if (!is.null(shadow_res)) {
          log_event(
            runtime$logger,
            "info",
            "evaluated shadow demand forecast model",
            fields = list(
              peer = caller,
              shadow_outcome = shadow_res@outcome@name,
              shadow_model_id = shadow_res@model_id,
              shadow_model_version = shadow_res@model_version,
              shadow_confidence = shadow_res@confidence
            )
          )
        }

        proto_out <- build_demand_forecast_proto(res)
        rgrpc::grpc_reply(ev, proto_out)
        record_grpc_call(runtime$metrics_registry, ev$method, "OK")
        next
      }

      if (identical(ev$method, "/grpc.health.v1.Health/Check")) {
        hreq <- rgrpc::grpc_decode(ev$request, "grpc.health.v1.HealthCheckRequest")
        svc_query <- as.character(hreq$service)
        if (svc_query %in% c("", "insight.v1.InsightService")) {
          serving_code <- if (isTRUE(runtime$state$draining)) 2L else 1L
          hresp <- RProtoBuf::new(
            RProtoBuf::P("grpc.health.v1.HealthCheckResponse"),
            status = serving_code
          )
          rgrpc::grpc_reply(ev, hresp)
          record_grpc_call(runtime$metrics_registry, ev$method, "OK")
        } else {
          reply_grpc_error(runtime, ev, "NOT_FOUND", sprintf("unknown service '%s'", svc_query))
        }
        next
      }

      if (identical(ev$method, "/grpc.reflection.v1.ServerReflection/ServerReflectionInfo")) {
        handle_reflection_message(ev, ev$request, runtime$refl_index)
        runtime$state$active_streams[[ev_key]] <- ev
        rgrpc::grpc_read(ev)
        next
      }

      reply_grpc_error(runtime, ev, "UNIMPLEMENTED", sprintf("unimplemented method %s", ev$method))
      next
    }

    if (identical(ev$type, "stream_msg")) {
      stream_req <- runtime$state$active_streams[[ev_key]]
      if (!is.null(stream_req)) {
        handle_reflection_message(stream_req, ev$request, runtime$refl_index)
        rgrpc::grpc_read(stream_req)
      }
      next
    }

    if (ev$type %in% c("client_done", "cancelled")) {
      stream_req <- runtime$state$active_streams[[ev_key]]
      if (!is.null(stream_req)) {
        if (identical(ev$type, "client_done")) {
          rgrpc::grpc_finish(stream_req)
          record_grpc_call(runtime$metrics_registry, stream_req$method, "OK")
        } else {
          record_grpc_call(runtime$metrics_registry, stream_req$method, "CANCELLED")
        }
        runtime$state$active_streams[[ev_key]] <- NULL
      }
    }
  }

  return(invisible(length(events)))
}

stop_insight_grpc_server <- function(runtime) {
  if (!is.null(runtime) && !is.null(runtime$server)) {
    runtime$state$draining <- TRUE
    rgrpc::grpc_close(runtime$server)
  }

  return(invisible(TRUE))
}
