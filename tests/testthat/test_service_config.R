make_valid_test_env <- function(pki_dir, model_dir, contracts_dir) {
  return(
    c(
      KINETIX_INSIGHT_SERVICE_VERSION = "0.1.0-test",
      KINETIX_INSIGHT_GRPC_HOST = "127.0.0.1",
      KINETIX_INSIGHT_GRPC_PORT = "50061",
      KINETIX_INSIGHT_HTTP_HOST = "127.0.0.1",
      KINETIX_INSIGHT_HTTP_PORT = "8015",
      KINETIX_INSIGHT_LOG_LEVEL = "info",
      KINETIX_PKI_DIR = pki_dir,
      KINETIX_TRUST_DOMAIN = "kinetix.local",
      KINETIX_GRPC_ALLOWED_CALLERS = "identity@insight.v1.InsightService/ParseAddress",
      KINETIX_INSIGHT_MODEL_DIR = model_dir,
      KINETIX_INSIGHT_CONTRACTS_PROTO_DIR = contracts_dir,
      KINETIX_INSIGHT_SHUTDOWN_GRACE_SECONDS = "25"
    )
  )
}

testthat::test_that("read_service_config fails fast naming all missing variables without leaking values", {
  secret_like <- "DO-NOT-PRINT-THIS-VALUE-998877"
  res <- read_service_config(
    c(
      KINETIX_INSIGHT_GRPC_PORT = secret_like,
      KINETIX_GRPC_ALLOWED_CALLERS = secret_like
    )
  )

  testthat::expect_false(res$ok)
  testthat::expect_true(length(res$errors) >= 10L)
  combined <- paste(res$errors, collapse = "\n")
  testthat::expect_false(grepl(secret_like, combined, fixed = TRUE))
  testthat::expect_true(grepl("KINETIX_INSIGHT_SERVICE_VERSION", combined, fixed = TRUE))
  testthat::expect_true(grepl("KINETIX_PKI_DIR", combined, fixed = TRUE))
})

testthat::test_that("read_service_config validates PKI files, distinct ports, contracts, and forbids .rds", {
  pki_dir <- file.path(insight_repo_root, "tests", "fixtures", "pki", "insight")
  contracts_dir <- file.path(insight_repo_root, ".contracts", "proto")
  model_dir <- tempfile("insight-models-")
  dir.create(model_dir, recursive = TRUE)
  on.exit(unlink(model_dir, recursive = TRUE), add = TRUE)

  valid_env <- make_valid_test_env(pki_dir, model_dir, contracts_dir)
  ok_res <- read_service_config(valid_env)
  testthat::expect_true(ok_res$ok)
  testthat::expect_equal(ok_res$config$grpc_port, 50061L)
  testthat::expect_equal(ok_res$config$http_port, 8015L)

  same_port_env <- valid_env
  same_port_env[["KINETIX_INSIGHT_HTTP_PORT"]] <- "50061"
  same_res <- read_service_config(same_port_env)
  testthat::expect_false(same_res$ok)

  bad_rds <- file.path(model_dir, "poison.rds")
  writeLines("not-allowed", bad_rds)
  rds_res <- read_service_config(valid_env)
  testthat::expect_false(rds_res$ok)
  testthat::expect_true(any(grepl("\\.rds", rds_res$errors)))
})
