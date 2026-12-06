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
    structure(
      list(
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
      ),
      class = "service_config"
    )
  )
}
