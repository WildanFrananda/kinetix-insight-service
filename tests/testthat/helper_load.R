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
