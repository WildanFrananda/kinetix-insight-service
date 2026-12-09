find_repo_root <- function() {
  candidates <- c(".", "../..")
  for (cand in candidates) {
    if (file.exists(file.path(cand, "R", "bootstrap.R"))) {
      return(normalizePath(cand, mustWork = TRUE))
    }
  }

  stop("could not locate kinetix-insight-service repository root")
}

insight_repo_root <- find_repo_root()
source(file.path(insight_repo_root, "R", "bootstrap.R"), local = FALSE, encoding = "UTF-8")
load_service_sources(insight_repo_root)
source(
  file.path(insight_repo_root, "tests", "fakes", "fake_address_model_port.R"),
  local = FALSE,
  encoding = "UTF-8"
)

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
