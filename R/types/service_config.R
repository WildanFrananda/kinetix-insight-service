service_config_class <- S7::new_class(
  "service_config",
  package = NULL,
  properties = list(
    service_version = S7::class_character,
    grpc_host = S7::class_character,
    grpc_port = S7::class_integer,
    http_host = S7::class_character,
    http_port = S7::class_integer,
    log_level = S7::class_character,
    pki_dir = S7::class_character,
    trust_domains = S7::class_character,
    allow_list = S7::class_any,
    model_dir = S7::class_character,
    contracts_proto_dir = S7::class_character,
    shutdown_grace_seconds = S7::class_integer
  ),
  validator = function(self) {
    if (!inherits(self@allow_list, "allow_list")) {
      return("allow_list must be an allow_list")
    }
    if (length(self@grpc_port) != 1L || is.na(self@grpc_port)) {
      return("grpc_port must be a non-NA integer scalar")
    }
    if (length(self@http_port) != 1L || is.na(self@http_port)) {
      return("http_port must be a non-NA integer scalar")
    }
    if (length(self@shutdown_grace_seconds) != 1L || is.na(self@shutdown_grace_seconds)) {
      return("shutdown_grace_seconds must be a non-NA integer scalar")
    }
    return(NULL)
  }
)

new_service_config <- function(
  service_version,
  grpc_host,
  grpc_port,
  http_host,
  http_port,
  log_level,
  pki_dir,
  trust_domains,
  allow_list,
  model_dir,
  contracts_proto_dir,
  shutdown_grace_seconds
) {
  return(
    service_config_class(
      service_version = service_version,
      grpc_host = grpc_host,
      grpc_port = as.integer(grpc_port),
      http_host = http_host,
      http_port = as.integer(http_port),
      log_level = log_level,
      pki_dir = pki_dir,
      trust_domains = trust_domains,
      allow_list = allow_list,
      model_dir = model_dir,
      contracts_proto_dir = contracts_proto_dir,
      shutdown_grace_seconds = as.integer(shutdown_grace_seconds)
    )
  )
}
