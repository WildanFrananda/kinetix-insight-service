unmatched_http_route <- "(unmatched)"

start_observability_server <- function(host, port, metrics_registry, readiness_fn) {
  app <- list(
    call = function(req) {
      started <- proc.time()[["elapsed"]]
      method <- toupper(as.character(req$REQUEST_METHOD))
      path <- as.character(req$PATH_INFO)

      status <- 404L
      route <- unmatched_http_route
      headers <- list("Content-Type" = "application/json; charset=utf-8")
      body <- '{"error":"not_found"}'

      if (identical(method, "GET") && identical(path, "/health")) {
        status <- 200L
        route <- "/health"
        body <- '{"status":"ok"}'
      } else if (identical(method, "GET") && identical(path, "/health/ready")) {
        route <- "/health/ready"
        if (isTRUE(readiness_fn())) {
          status <- 200L
          body <- '{"status":"ready"}'
        } else {
          status <- 503L
          body <- '{"status":"not_ready"}'
        }
      } else if (identical(method, "GET") && identical(path, "/metrics")) {
        status <- 200L
        route <- "/metrics"
        headers <- list("Content-Type" = "text/plain; version=0.0.4; charset=utf-8")
        elapsed <- proc.time()[["elapsed"]] - started
        record_http_request(metrics_registry, method, route, status, elapsed)
        body <- render_prometheus_metrics(metrics_registry)
        return(
          list(
            status = status,
            headers = headers,
            body = body
          )
        )
      }

      elapsed <- proc.time()[["elapsed"]] - started
      record_http_request(metrics_registry, method, route, status, elapsed)

      return(
        list(
          status = status,
          headers = headers,
          body = body
        )
      )
    }
  )

  handle <- httpuv::startServer(
    host = host,
    port = as.integer(port),
    app = app
  )

  return(handle)
}

stop_observability_server <- function(handle) {
  if (!is.null(handle)) {
    httpuv::stopServer(handle)
  }

  return(invisible(TRUE))
}
