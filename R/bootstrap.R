load_service_sources <- function(root_dir = ".") {
  ordered_dirs <- c(
    file.path(root_dir, "R", "types"),
    file.path(root_dir, "R", "domain"),
    file.path(root_dir, "R", "application", "ports"),
    file.path(root_dir, "R", "application"),
    file.path(root_dir, "R", "infrastructure", "config"),
    file.path(root_dir, "R", "infrastructure", "observability"),
    file.path(root_dir, "R", "infrastructure", "registry"),
    file.path(root_dir, "R", "infrastructure", "http"),
    file.path(root_dir, "R", "infrastructure", "grpc")
  )

  for (d in ordered_dirs) {
    if (!dir.exists(d)) {
      stop(sprintf("missing required source directory: %s", d))
    }

    files <- sort(
      list.files(
        path = d,
        pattern = "\\.[Rr]$",
        recursive = FALSE,
        full.names = TRUE
      )
    )

    for (f in files) {
      source(f, local = FALSE, encoding = "UTF-8")
    }
  }

  return(invisible(TRUE))
}
