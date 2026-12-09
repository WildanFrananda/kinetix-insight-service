model_descriptor_class <- S7::new_class(
  "model_descriptor",
  package = NULL,
  properties = list(
    model_id = S7::class_character,
    model_version = S7::class_character,
    format = S7::class_character,
    commit_sha = S7::class_character
  ),
  validator = function(self) {
    vals <- list(
      model_id = self@model_id,
      model_version = self@model_version,
      format = self@format,
      commit_sha = self@commit_sha
    )
    for (nm in names(vals)) {
      v <- vals[[nm]]
      if (length(v) != 1L || is.na(v) || !nzchar(v)) {
        return(sprintf("model_descriptor '%s' must be a non-empty string", nm))
      }
    }
    return(NULL)
  }
)

new_model_descriptor <- function(
  model_id,
  model_version,
  format,
  commit_sha
) {
  return(
    model_descriptor_class(
      model_id = model_id,
      model_version = model_version,
      format = format,
      commit_sha = commit_sha
    )
  )
}
