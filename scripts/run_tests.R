run_test_suite <- function() {
  results <- testthat::test_dir(
    path = "tests/testthat",
    reporter = "summary",
    stop_on_failure = FALSE
  )

  df <- as.data.frame(results)
  passed <- if (nrow(df) > 0L) sum(df$passed) else 0L
  failed <- if (nrow(df) > 0L) sum(df$failed) else 0L
  errors <- if (nrow(df) > 0L) sum(as.integer(df$error)) else 0L
  skipped <- if (nrow(df) > 0L) sum(as.integer(df$skipped)) else 0L

  cat(
    sprintf(
      "\ntestthat summary: files=%d assertions_passed=%d failed=%d errors=%d skipped=%d\n",
      nrow(df),
      passed,
      failed,
      errors,
      skipped
    )
  )

  if (nrow(df) == 0L || passed == 0L) {
    writeLines("no test assertions executed", con = stderr())
    quit(status = 1L, save = "no")
  }

  if (failed > 0L || errors > 0L || skipped > 0L) {
    quit(status = 1L, save = "no")
  }

  return(invisible(TRUE))
}

run_test_suite()
