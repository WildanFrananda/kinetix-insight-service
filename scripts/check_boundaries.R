check_no_stray_protos <- function() {
  all_files <- list.files(
    path = ".",
    pattern = "\\.proto$",
    recursive = TRUE,
    all.files = TRUE,
    full.names = TRUE
  )

  normalized <- sub("^\\./", "", all_files)
  stray <- normalized[!startsWith(normalized, ".contracts/") & !startsWith(normalized, "renv/")]
  if (length(stray) > 0L) {
    return(sprintf("wire contract defined outside kinetix-contracts: %s", stray))
  }

  return(character(0))
}

check_domain_purity <- function() {
  domain_files <- list.files(
    path = "R/domain",
    pattern = "\\.[Rr]$",
    recursive = TRUE,
    full.names = TRUE
  )

  if (length(domain_files) == 0L) {
    return("no files found in R/domain")
  }

  forbidden_symbols <- c(
    "library",
    "require",
    "requireNamespace",
    "source",
    "Sys.getenv",
    "Sys.setenv",
    "readLines",
    "writeLines",
    "readRDS",
    "saveRDS",
    "system",
    "system2",
    "socketConnection",
    "url"
  )

  problems <- character(0)
  for (path in domain_files) {
    parsed <- parse(file = path, keep.source = TRUE)
    pd <- utils::getParseData(parsed)
    ns_calls <- pd[pd$token %in% c("NS_GET", "NS_GET_INT"), , drop = FALSE]
    if (nrow(ns_calls) > 0L) {
      for (i in seq_len(nrow(ns_calls))) {
        problems <- c(
          problems,
          sprintf("%s:%d external namespace operator forbidden in R/domain", path, ns_calls$line1[[i]])
        )
      }
    }

    sym_calls <- pd[pd$token == "SYMBOL_FUNCTION_CALL" & pd$text %in% forbidden_symbols, , drop = FALSE]
    if (nrow(sym_calls) > 0L) {
      for (i in seq_len(nrow(sym_calls))) {
        problems <- c(
          problems,
          sprintf(
            "%s:%d forbidden impure call '%s' in R/domain",
            path,
            sym_calls$line1[[i]],
            sym_calls$text[[i]]
          )
        )
      }
    }
  }

  return(problems)
}

check_one_type_per_file <- function() {
  type_files <- list.files(
    path = "R/types",
    pattern = "\\.[Rr]$",
    recursive = TRUE,
    full.names = TRUE
  )

  if (length(type_files) == 0L) {
    return("no files found in R/types")
  }

  problems <- character(0)
  for (path in type_files) {
    stem <- tools::file_path_sans_ext(basename(path))
    expected_ctor <- paste0("new_", stem)
    expected_cls <- paste0(stem, "_class")
    env <- new.env(parent = baseenv())
    sys.source(path, envir = env)
    bindings <- ls(env, all.names = TRUE)
    ctors <- bindings[startsWith(bindings, "new_")]

    if (!identical(ctors, expected_ctor)) {
      problems <- c(
        problems,
        sprintf(
          "%s must define exactly one constructor '%s', found: %s",
          path,
          expected_ctor,
          paste(ctors, collapse = ", ")
        )
      )
    }

    if (!(expected_cls %in% bindings) || !inherits(env[[expected_cls]], "S7_class")) {
      problems <- c(
        problems,
        sprintf("%s must define S7 class '%s'", path, expected_cls)
      )
    }
  }

  r_all_files <- list.files(
    path = c("R/types", "R/domain", "R/application", "R/infrastructure"),
    pattern = "\\.[Rr]$",
    recursive = TRUE,
    full.names = TRUE
  )

  for (path in r_all_files) {
    parsed <- parse(file = path, keep.source = TRUE)
    pd <- utils::getParseData(parsed)
    cls_calls <- pd[pd$token == "SYMBOL_FUNCTION_CALL" & pd$text == "structure", , drop = FALSE]
    if (nrow(cls_calls) > 0L) {
      for (i in seq_len(nrow(cls_calls))) {
        problems <- c(
          problems,
          sprintf("%s:%d raw structure() is forbidden; use S7::new_class in R/types", path, cls_calls$line1[[i]])
        )
      }
    }
  }

  return(problems)
}

run_boundary_checks <- function() {
  problems <- c(
    check_no_stray_protos(),
    check_domain_purity(),
    check_one_type_per_file()
  )

  if (length(problems) > 0L) {
    writeLines(problems, con = stderr())
    quit(status = 1L, save = "no")
  }

  cat("hexagonal boundary check passed\n")
  return(invisible(TRUE))
}

run_boundary_checks()
