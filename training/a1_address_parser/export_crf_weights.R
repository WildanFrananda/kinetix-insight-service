parse_crfsuite_summary_lines <- function(lines) {
  lbl_start <- grep("^LABELS = \\{$", lines)
  trans_start <- grep("^TRANSITIONS = \\{$", lines)
  feat_start <- grep("^STATE_FEATURES = \\{$", lines)

  if (length(lbl_start) != 1L || length(trans_start) != 1L || length(feat_start) != 1L) {
    stop("unexpected crfsuite summary format", call. = FALSE)
  }

  read_block <- function(start_idx) {
    end_rel <- which(lines[(start_idx + 1L):length(lines)] == "}")[[1L]]
    if (end_rel <= 1L) {
      return(character(0))
    }
    return(lines[(start_idx + 1L):(start_idx + end_rel - 1L)])
  }

  lbl_lines <- read_block(lbl_start)
  lbl_clean <- trimws(lbl_lines)
  lbl_clean <- lbl_clean[nzchar(lbl_clean)]
  lbl_ids <- as.integer(sub(":.*$", "", lbl_clean))
  lbl_names <- trimws(sub("^[0-9]+:\\s*", "", lbl_clean))
  ord <- order(lbl_ids)
  labels <- lbl_names[ord]
  k <- length(labels)
  label_to_idx <- seq_len(k) - 1L
  names(label_to_idx) <- labels

  transitions <- matrix(0.0, nrow = k, ncol = k)
  trans_lines <- trimws(read_block(trans_start))
  trans_lines <- trans_lines[nzchar(trans_lines)]
  for (ln in trans_lines) {
    body <- sub("^\\([0-9]+\\)\\s+", "", ln)
    parts <- strsplit(body, " --> ", fixed = TRUE)[[1L]]
    if (length(parts) != 2L) {
      next
    }
    from_lbl <- parts[[1L]]
    rhs <- strsplit(parts[[2L]], ": ", fixed = TRUE)[[1L]]
    if (length(rhs) != 2L) {
      next
    }
    to_lbl <- rhs[[1L]]
    weight <- as.double(rhs[[2L]])
    if (from_lbl %in% labels && to_lbl %in% labels && is.finite(weight)) {
      transitions[label_to_idx[[from_lbl]] + 1L, label_to_idx[[to_lbl]] + 1L] <- round(weight, 6L)
    }
  }

  feat_lines <- trimws(read_block(feat_start))
  feat_lines <- feat_lines[nzchar(feat_lines)]
  feat_env <- new.env(hash = TRUE, parent = emptyenv(), size = max(1024L, length(feat_lines)))

  for (ln in feat_lines) {
    body <- sub("^\\([0-9]+\\)\\s+", "", ln)
    arrow_pos <- regexpr(" --> ", body, fixed = TRUE)[[1L]]
    if (arrow_pos < 2L) {
      next
    }
    attr_key <- substr(body, 1L, arrow_pos - 1L)
    rhs <- substring(body, arrow_pos + 5L)
    colon_pos <- regexpr(": ", rhs, fixed = TRUE)[[1L]]
    if (colon_pos < 2L) {
      next
    }
    lbl_name <- substr(rhs, 1L, colon_pos - 1L)
    weight <- as.double(substring(rhs, colon_pos + 2L))
    if (!(lbl_name %in% labels) || !is.finite(weight)) {
      next
    }

    lbl_idx <- unname(label_to_idx[[lbl_name]])
    entry <- c(lbl_idx, round(weight, 6L))
    if (exists(attr_key, envir = feat_env, inherits = FALSE)) {
      prev <- get(attr_key, envir = feat_env, inherits = FALSE)
      assign(attr_key, c(prev, list(entry)), envir = feat_env)
    } else {
      assign(attr_key, list(entry), envir = feat_env)
    }
  }

  attr_names <- sort(ls(feat_env, all.names = TRUE))
  state_features <- vector("list", length(attr_names))
  names(state_features) <- attr_names
  for (nm in attr_names) {
    state_features[[nm]] <- get(nm, envir = feat_env, inherits = FALSE)
  }

  trans_rows <- lapply(seq_len(k), function(i) as.numeric(transitions[i, ]))

  return(
    list(
      labels = labels,
      transitions = trans_rows,
      state_features = state_features
    )
  )
}

export_crf_weights_json <- function(crf_path, out_json_path, model_commit = "") {
  if (!file.exists(crf_path)) {
    stop(sprintf("crfsuite model file not found: %s", crf_path), call. = FALSE)
  }

  model <- crfsuite::as.crf(crf_path)
  tmp_dump <- tempfile(pattern = "crfsuite-dump-", fileext = ".txt")
  on.exit(unlink(tmp_dump), add = TRUE)

  invisible(utils::capture.output(summary(model, file = tmp_dump)))
  lines <- readLines(tmp_dump, warn = FALSE, encoding = "UTF-8")
  parsed <- parse_crfsuite_summary_lines(lines)
  parsed$model_commit <- as.character(model_commit)

  jsonlite::write_json(
    parsed,
    path = out_json_path,
    auto_unbox = TRUE,
    digits = 6L
  )

  return(invisible(out_json_path))
}

run_export_crf_weights_cli <- function(args) {
  if (length(args) < 2L) {
    stop("usage: Rscript export_crf_weights.R <address.crfsuite> <out.json> [commit_sha]", call. = FALSE)
  }

  commit_sha <- if (length(args) >= 3L) args[[3L]] else ""
  export_crf_weights_json(args[[1L]], args[[2L]], model_commit = commit_sha)
  return(invisible(TRUE))
}

if (sys.nframe() == 0L) {
  run_export_crf_weights_cli(commandArgs(trailingOnly = TRUE))
}
