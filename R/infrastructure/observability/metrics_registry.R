prometheus_default_buckets <- c(
  0.005,
  0.01,
  0.025,
  0.05,
  0.1,
  0.25,
  0.5,
  1.0,
  2.5,
  5.0,
  10.0
)

escape_prom_label <- function(value) {
  s <- as.character(value)
  s <- gsub("\\\\", "\\\\\\\\", s)
  s <- gsub("\"", "\\\\\"", s)
  s <- gsub("\n", "\\\\n", s)
  return(s)
}

new_metrics_registry <- function(service_name, service_version, grpc_methods = character(0)) {
  state <- new.env(parent = emptyenv())
  state$service_name <- service_name
  state$service_version <- service_version
  state$grpc_calls <- list()
  state$http_requests <- list()
  state$http_durations <- list()
  state$predictions <- list()

  reg <- list(state = state)

  for (m in grpc_methods) {
    key <- paste(m, "OK", sep = "\t")
    state$grpc_calls[[key]] <- list(method = m, code = "OK", count = 0.0)
  }

  for (route in c("/health", "/health/ready", "/metrics")) {
    hkey <- paste("GET", route, "200", sep = "\t")
    state$http_requests[[hkey]] <- list(method = "GET", route = route, status = "200", count = 0.0)
    dkey <- paste("GET", route, sep = "\t")
    state$http_durations[[dkey]] <- list(
      method = "GET",
      route = route,
      buckets = rep(0.0, length(prometheus_default_buckets)),
      count = 0.0,
      sum = 0.0
    )
  }

  pkey <- paste("address_parser", "UNSCORED", "none", sep = "\t")
  state$predictions[[pkey]] <- list(
    model_task = "address_parser",
    outcome = "UNSCORED",
    model_version = "none",
    count = 0.0
  )

  return(reg)
}

record_grpc_call <- function(registry, full_method, grpc_code) {
  key <- paste(full_method, grpc_code, sep = "\t")
  entry <- registry$state$grpc_calls[[key]]
  if (is.null(entry)) {
    entry <- list(method = full_method, code = grpc_code, count = 0.0)
  }

  entry$count <- entry$count + 1.0
  registry$state$grpc_calls[[key]] <- entry
  return(invisible(TRUE))
}

record_http_request <- function(registry, method, route, status_code, duration_seconds) {
  status_str <- as.character(as.integer(status_code))
  hkey <- paste(method, route, status_str, sep = "\t")
  hentry <- registry$state$http_requests[[hkey]]
  if (is.null(hentry)) {
    hentry <- list(method = method, route = route, status = status_str, count = 0.0)
  }

  hentry$count <- hentry$count + 1.0
  registry$state$http_requests[[hkey]] <- hentry

  dkey <- paste(method, route, sep = "\t")
  dentry <- registry$state$http_durations[[dkey]]
  if (is.null(dentry)) {
    dentry <- list(
      method = method,
      route = route,
      buckets = rep(0.0, length(prometheus_default_buckets)),
      count = 0.0,
      sum = 0.0
    )
  }

  dur <- max(0.0, as.double(duration_seconds))
  hits <- as.double(dur <= prometheus_default_buckets)
  dentry$buckets <- dentry$buckets + hits
  dentry$count <- dentry$count + 1.0
  dentry$sum <- dentry$sum + dur
  registry$state$http_durations[[dkey]] <- dentry
  return(invisible(TRUE))
}

record_prediction <- function(registry, model_task, outcome_name, model_version) {
  ver <- if (nzchar(model_version)) model_version else "none"
  key <- paste(model_task, outcome_name, ver, sep = "\t")
  entry <- registry$state$predictions[[key]]
  if (is.null(entry)) {
    entry <- list(
      model_task = model_task,
      outcome = outcome_name,
      model_version = ver,
      count = 0.0
    )
  }

  entry$count <- entry$count + 1.0
  registry$state$predictions[[key]] <- entry
  return(invisible(TRUE))
}

render_prometheus_metrics <- function(registry) {
  st <- registry$state
  lines <- c(
    "# HELP kinetix_build_info Always 1. Carries the service name and build version as labels.",
    "# TYPE kinetix_build_info gauge",
    sprintf(
      'kinetix_build_info{service="%s",version="%s"} 1',
      escape_prom_label(st$service_name),
      escape_prom_label(st$service_version)
    ),
    "# HELP kinetix_grpc_server_calls_total gRPC calls this service answered, by method and the code it returned.",
    "# TYPE kinetix_grpc_server_calls_total counter"
  )

  for (key in sort(names(st$grpc_calls))) {
    item <- st$grpc_calls[[key]]
    lines <- c(
      lines,
      sprintf(
        'kinetix_grpc_server_calls_total{grpc_method="%s",grpc_code="%s"} %.0f',
        escape_prom_label(item$method),
        escape_prom_label(item$code),
        item$count
      )
    )
  }

  lines <- c(
    lines,
    "# HELP kinetix_http_requests_total HTTP requests served, by method, route template and status.",
    "# TYPE kinetix_http_requests_total counter"
  )

  for (key in sort(names(st$http_requests))) {
    item <- st$http_requests[[key]]
    lines <- c(
      lines,
      sprintf(
        'kinetix_http_requests_total{method="%s",route="%s",status="%s"} %.0f',
        escape_prom_label(item$method),
        escape_prom_label(item$route),
        escape_prom_label(item$status),
        item$count
      )
    )
  }

  lines <- c(
    lines,
    "# HELP kinetix_http_request_duration_seconds HTTP request duration in seconds.",
    "# TYPE kinetix_http_request_duration_seconds histogram"
  )

  for (key in sort(names(st$http_durations))) {
    item <- st$http_durations[[key]]
    m <- escape_prom_label(item$method)
    r <- escape_prom_label(item$route)
    for (i in seq_along(prometheus_default_buckets)) {
      lines <- c(
        lines,
        sprintf(
          'kinetix_http_request_duration_seconds_bucket{method="%s",route="%s",le="%s"} %.0f',
          m,
          r,
          format(prometheus_default_buckets[[i]], trim = TRUE, scientific = FALSE),
          item$buckets[[i]]
        )
      )
    }

    lines <- c(
      lines,
      sprintf(
        'kinetix_http_request_duration_seconds_bucket{method="%s",route="%s",le="+Inf"} %.0f',
        m,
        r,
        item$count
      ),
      sprintf('kinetix_http_request_duration_seconds_sum{method="%s",route="%s"} %.6f', m, r, item$sum),
      sprintf('kinetix_http_request_duration_seconds_count{method="%s",route="%s"} %.0f', m, r, item$count)
    )
  }

  lines <- c(
    lines,
    "# HELP kinetix_insight_predictions_total Model scoring evaluations by task, outcome and model version.",
    "# TYPE kinetix_insight_predictions_total counter"
  )

  for (key in sort(names(st$predictions))) {
    item <- st$predictions[[key]]
    lines <- c(
      lines,
      sprintf(
        'kinetix_insight_predictions_total{model_task="%s",outcome="%s",model_version="%s"} %.0f',
        escape_prom_label(item$model_task),
        escape_prom_label(item$outcome),
        escape_prom_label(item$model_version),
        item$count
      )
    )
  }

  return(paste0(paste(lines, collapse = "\n"), "\n"))
}
