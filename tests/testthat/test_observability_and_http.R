testthat::test_that("observability server serves health, readiness, unmatched 404, and Prometheus metrics", {
  reg <- new_metrics_registry(
    service_name = "kinetix-insight-service",
    service_version = "0.1.0-test",
    grpc_methods = insight_rpc_methods
  )

  ready_state <- new.env(parent = emptyenv())
  ready_state$ready <- TRUE

  http_port <- httpuv::randomPort()
  srv <- start_observability_server(
    host = "127.0.0.1",
    port = http_port,
    metrics_registry = reg,
    readiness_fn = function() {
      return(ready_state$ready)
    }
  )
  on.exit(stop_observability_server(srv), add = TRUE)

  bg_fetch <- function(path) {
    body_file <- tempfile("http-body-")
    code_file <- tempfile("http-code-")
    on.exit(unlink(c(body_file, code_file)), add = TRUE)

    system2(
      "curl",
      c(
        "-s",
        "-o",
        body_file,
        "-w",
        "%{http_code}",
        sprintf("http://127.0.0.1:%d%s", http_port, path)
      ),
      stdout = code_file,
      stderr = FALSE,
      wait = FALSE
    )

    deadline <- proc.time()[["elapsed"]] + 5.0
    repeat {
      httpuv::service(timeoutMs = 10L)
      if (file.exists(code_file) && nzchar(paste(readLines(code_file, warn = FALSE), collapse = ""))) {
        break
      }
      if (proc.time()[["elapsed"]] > deadline) {
        stop("timed out waiting for background curl")
      }
    }

    return(
      list(
        status = as.integer(trimws(paste(readLines(code_file, warn = FALSE), collapse = ""))),
        body = paste(readLines(body_file, warn = FALSE), collapse = "\n")
      )
    )
  }

  r_health <- bg_fetch("/health")
  testthat::expect_equal(r_health$status, 200L)
  testthat::expect_equal(r_health$body, '{"status":"ok"}')

  r_ready <- bg_fetch("/health/ready")
  testthat::expect_equal(r_ready$status, 200L)

  ready_state$ready <- FALSE
  r_not_ready <- bg_fetch("/health/ready")
  testthat::expect_equal(r_not_ready$status, 503L)

  r_404 <- bg_fetch("/does-not-exist")
  testthat::expect_equal(r_404$status, 404L)

  r_metrics <- bg_fetch("/metrics")
  testthat::expect_equal(r_metrics$status, 200L)
  testthat::expect_true(
    grepl(
      'kinetix_build_info\\{service="kinetix-insight-service",version="0\\.1\\.0-test"\\} 1',
      r_metrics$body
    )
  )
  testthat::expect_true(
    grepl(
      'kinetix_grpc_server_calls_total\\{grpc_method="/insight\\.v1\\.InsightService/ParseAddress",grpc_code="OK"\\} 0',
      r_metrics$body
    )
  )
  testthat::expect_true(
    grepl(
      'kinetix_http_requests_total\\{method="GET",route="\\(unmatched\\)",status="404"\\} 1',
      r_metrics$body
    )
  )
})
