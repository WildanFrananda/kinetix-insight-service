list_r_files <- function(dirs) {
  existing <- dirs[dir.exists(dirs)]
  if (length(existing) == 0L) {
    return(character(0))
  }

  files <- unlist(
    lapply(
      existing,
      function(d) {
        return(
          list.files(
            path = d,
            pattern = "\\.[Rr]$",
            recursive = TRUE,
            full.names = TRUE
          )
        )
      }
    ),
    use.names = FALSE
  )

  return(sort(unique(files)))
}

check_no_rds_files <- function(root_dir) {
  all_files <- list.files(
    path = root_dir,
    recursive = TRUE,
    all.files = TRUE,
    full.names = TRUE
  )

  filtered <- all_files[!grepl("(^|/)(\\.git|renv)/", all_files)]
  bad <- filtered[grepl("\\.rds$", filtered, ignore.case = TRUE)]
  if (length(bad) > 0L) {
    return(sprintf("forbidden .rds file present: %s", bad))
  }

  return(character(0))
}

check_file_ast_rules <- function(path) {
  lines <- readLines(path, warn = FALSE, encoding = "UTF-8")
  parsed <- parse(file = path, keep.source = TRUE)
  pd <- utils::getParseData(parsed)
  problems <- character(0)

  if (is.null(pd) || nrow(pd) == 0L) {
    return(problems)
  }

  comments <- pd[pd$token == "COMMENT", , drop = FALSE]
  if (nrow(comments) > 0L) {
    for (i in seq_len(nrow(comments))) {
      problems <- c(
        problems,
        sprintf("%s:%d comments are forbidden in code", path, comments$line1[[i]])
      )
    }
  }

  terminals <- pd[pd$terminal, , drop = FALSE]
  if (nrow(terminals) > 1L) {
    for (i in 2:nrow(terminals)) {
      tok <- terminals$token[[i]]
      if (identical(tok, "'{'")) {
        prev_line <- terminals$line2[[i - 1L]]
        curr_line <- terminals$line1[[i]]
        if (curr_line != prev_line) {
          problems <- c(
            problems,
            sprintf("%s:%d opening brace must stay on the line that opens it", path, curr_line)
          )
        }

        if (curr_line < length(lines) && trimws(lines[[curr_line + 1L]]) == "") {
          problems <- c(
            problems,
            sprintf("%s:%d blank line immediately inside opening brace", path, curr_line + 1L)
          )
        }
      }

      if (identical(tok, "'}'")) {
        curr_line <- terminals$line1[[i]]
        if (curr_line > 1L && trimws(lines[[curr_line - 1L]]) == "") {
          problems <- c(
            problems,
            sprintf("%s:%d blank line immediately before closing brace", path, curr_line - 1L)
          )
        }
      }
    }
  }

  return(problems)
}

run_house_style_check <- function() {
  problems <- check_no_rds_files(".")
  r_files <- list_r_files(c("R", "scripts", "tests", "training", "huggingface"))
  if (length(r_files) == 0L) {
    stop("no R source files found to inspect")
  }

  for (f in r_files) {
    problems <- c(problems, check_file_ast_rules(f))
  }

  if (length(problems) > 0L) {
    writeLines(problems, con = stderr())
    quit(status = 1L, save = "no")
  }

  cat(sprintf("house style check passed (%d files)\n", length(r_files)))
  return(invisible(TRUE))
}

run_house_style_check()
