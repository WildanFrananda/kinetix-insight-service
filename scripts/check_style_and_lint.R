run_style_and_lint <- function() {
  targets <- c("R", "scripts", "tests", "training", "huggingface")
  existing <- targets[dir.exists(targets)]

  changed <- character(0)
  for (d in existing) {
    styled <- styler::style_dir(
      path = d,
      dry = "on",
      include_roxygen_examples = FALSE
    )
    changed <- c(changed, file.path(d, styled$file[styled$changed]))
  }

  if (length(changed) > 0L) {
    writeLines(
      sprintf("styler would modify: %s", changed),
      con = stderr()
    )
    quit(status = 1L, save = "no")
  }

  all_lints <- list()
  for (d in existing) {
    found <- lintr::lint_dir(path = d)
    if (length(found) > 0L) {
      all_lints <- c(all_lints, as.list(found))
    }
  }

  if (length(all_lints) > 0L) {
    for (item in all_lints) {
      cat(
        sprintf(
          "%s:%d:%d: [%s] %s\n",
          item$filename,
          item$line_number,
          item$column_number,
          item$linter,
          item$message
        ),
        file = stderr()
      )
    }
    quit(status = 1L, save = "no")
  }

  cat("styler and lintr passed with 0 issues\n")
  return(invisible(TRUE))
}

run_style_and_lint()
