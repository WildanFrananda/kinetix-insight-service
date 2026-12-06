parse_port_setting <- function(name, raw_val) {
  if (!nzchar(raw_val) || !grepl("^[0-9]+$", raw_val)) {
    return(list(ok = FALSE, error = sprintf("%s must be an integer in 1..65535", name)))
  }

  num <- suppressWarnings(as.integer(raw_val))
  if (is.na(num) || num < 1L || num > 65535L) {
    return(list(ok = FALSE, error = sprintf("%s must be an integer in 1..65535", name)))
  }

  return(list(ok = TRUE, value = num))
}

parse_positive_seconds <- function(name, raw_val) {
  if (!nzchar(raw_val) || !grepl("^[0-9]+$", raw_val)) {
    return(list(ok = FALSE, error = sprintf("%s must be a positive integer", name)))
  }

  num <- suppressWarnings(as.integer(raw_val))
  if (is.na(num) || num < 1L || num > 3600L) {
    return(list(ok = FALSE, error = sprintf("%s must be an integer in 1..3600", name)))
  }

  return(list(ok = TRUE, value = num))
}

read_service_config <- function(env = Sys.getenv()) {
  required_names <- c(
    "KINETIX_INSIGHT_SERVICE_VERSION",
    "KINETIX_INSIGHT_GRPC_HOST",
    "KINETIX_INSIGHT_GRPC_PORT",
    "KINETIX_INSIGHT_HTTP_HOST",
    "KINETIX_INSIGHT_HTTP_PORT",
    "KINETIX_INSIGHT_LOG_LEVEL",
    "KINETIX_PKI_DIR",
    "KINETIX_TRUST_DOMAIN",
    "KINETIX_GRPC_ALLOWED_CALLERS",
    "KINETIX_INSIGHT_MODEL_DIR",
    "KINETIX_INSIGHT_CONTRACTS_PROTO_DIR",
    "KINETIX_INSIGHT_SHUTDOWN_GRACE_SECONDS"
  )

  get_val <- function(key) {
    if (!is.null(names(env)) && (key %in% names(env))) {
      return(trimws(unname(as.character(env[[key]]))))
    }

    return("")
  }

  errors <- character(0)
  values <- list()

  for (nm in required_names) {
    v <- get_val(nm)
    values[[nm]] <- v
    if (!nzchar(v)) {
      errors <- c(errors, sprintf("missing required environment variable: %s", nm))
    }
  }

  valid_levels <- c("debug", "info", "warn", "error")
  if (nzchar(values$KINETIX_INSIGHT_LOG_LEVEL) && !(tolower(values$KINETIX_INSIGHT_LOG_LEVEL) %in% valid_levels)) {
    errors <- c(errors, "KINETIX_INSIGHT_LOG_LEVEL must be one of debug, info, warn, error")
  }

  grpc_port <- parse_port_setting("KINETIX_INSIGHT_GRPC_PORT", values$KINETIX_INSIGHT_GRPC_PORT)
  if (nzchar(values$KINETIX_INSIGHT_GRPC_PORT) && !grpc_port$ok) {
    errors <- c(errors, grpc_port$error)
  }

  http_port <- parse_port_setting("KINETIX_INSIGHT_HTTP_PORT", values$KINETIX_INSIGHT_HTTP_PORT)
  if (nzchar(values$KINETIX_INSIGHT_HTTP_PORT) && !http_port$ok) {
    errors <- c(errors, http_port$error)
  }

  if (grpc_port$ok && http_port$ok && grpc_port$value == http_port$value) {
    errors <- c(errors, "KINETIX_INSIGHT_GRPC_PORT and KINETIX_INSIGHT_HTTP_PORT must differ")
  }

  grace <- parse_positive_seconds(
    "KINETIX_INSIGHT_SHUTDOWN_GRACE_SECONDS",
    values$KINETIX_INSIGHT_SHUTDOWN_GRACE_SECONDS
  )
  if (nzchar(values$KINETIX_INSIGHT_SHUTDOWN_GRACE_SECONDS) && !grace$ok) {
    errors <- c(errors, grace$error)
  }

  domains <- parse_trust_domains(values$KINETIX_TRUST_DOMAIN)
  if (nzchar(values$KINETIX_TRUST_DOMAIN) && length(domains) == 0L) {
    errors <- c(errors, "KINETIX_TRUST_DOMAIN names no valid trust domain")
  }

  allow_list <- if (nzchar(values$KINETIX_GRPC_ALLOWED_CALLERS)) {
    parse_allow_list(values$KINETIX_GRPC_ALLOWED_CALLERS)
  } else {
    new_allow_list(list(), "missing callers")
  }

  if (nzchar(values$KINETIX_GRPC_ALLOWED_CALLERS) && !allow_list$ok) {
    errors <- c(errors, allow_list$errors)
  }

  if (nzchar(values$KINETIX_PKI_DIR)) {
    for (leaf_file in c("ca.pem", "tls.crt", "tls.key")) {
      candidate <- file.path(values$KINETIX_PKI_DIR, leaf_file)
      if (!file.exists(candidate) || file.access(candidate, 4) != 0L) {
        errors <- c(errors, sprintf("PKI file missing or unreadable in KINETIX_PKI_DIR: %s", leaf_file))
      }
    }
  }

  if (nzchar(values$KINETIX_INSIGHT_MODEL_DIR)) {
    if (!dir.exists(values$KINETIX_INSIGHT_MODEL_DIR)) {
      errors <- c(errors, "KINETIX_INSIGHT_MODEL_DIR does not exist")
    } else {
      rds_files <- list.files(
        path = values$KINETIX_INSIGHT_MODEL_DIR,
        pattern = "\\.rds$",
        ignore.case = TRUE,
        recursive = TRUE
      )
      if (length(rds_files) > 0L) {
        errors <- c(errors, "KINETIX_INSIGHT_MODEL_DIR contains forbidden .rds artefacts")
      }
    }
  }

  if (nzchar(values$KINETIX_INSIGHT_CONTRACTS_PROTO_DIR)) {
    insight_proto <- file.path(values$KINETIX_INSIGHT_CONTRACTS_PROTO_DIR, "insight", "v1", "insight.proto")
    if (!file.exists(insight_proto)) {
      errors <- c(errors, "KINETIX_INSIGHT_CONTRACTS_PROTO_DIR has no insight/v1/insight.proto")
    }
  }

  if (length(errors) > 0L) {
    return(new_config_result(ok = FALSE, config = NULL, errors = errors))
  }

  cfg <- new_service_config(
    service_version = values$KINETIX_INSIGHT_SERVICE_VERSION,
    grpc_host = values$KINETIX_INSIGHT_GRPC_HOST,
    grpc_port = grpc_port$value,
    http_host = values$KINETIX_INSIGHT_HTTP_HOST,
    http_port = http_port$value,
    log_level = tolower(values$KINETIX_INSIGHT_LOG_LEVEL),
    pki_dir = values$KINETIX_PKI_DIR,
    trust_domains = domains,
    allow_list = allow_list,
    model_dir = values$KINETIX_INSIGHT_MODEL_DIR,
    contracts_proto_dir = values$KINETIX_INSIGHT_CONTRACTS_PROTO_DIR,
    shutdown_grace_seconds = grace$value
  )

  return(new_config_result(ok = TRUE, config = cfg, errors = character(0)))
}

require_service_config <- function(env = Sys.getenv()) {
  res <- read_service_config(env)
  if (!res$ok) {
    stop(paste(c("service configuration invalid:", res$errors), collapse = "\n"), call. = FALSE)
  }

  return(res$config)
}
