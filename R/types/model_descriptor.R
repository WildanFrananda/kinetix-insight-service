new_model_descriptor <- function(
  model_id,
  model_version,
  format,
  commit_sha
) {
  for (pair in list(
    list(name = "model_id", value = model_id),
    list(name = "model_version", value = model_version),
    list(name = "format", value = format),
    list(name = "commit_sha", value = commit_sha)
  )) {
    if (!is.character(pair$value) || length(pair$value) != 1L || !nzchar(pair$value)) {
      stop(sprintf("model_descriptor '%s' must be a non-empty string", pair$name))
    }
  }

  return(
    structure(
      list(
        model_id = model_id,
        model_version = model_version,
        format = format,
        commit_sha = commit_sha
      ),
      class = "model_descriptor"
    )
  )
}
