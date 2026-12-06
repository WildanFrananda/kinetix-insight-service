log_level_ranks <- c(
  debug = 10L,
  info = 20L,
  warn = 30L,
  error = 40L
)

reserved_log_keys <- c(
  "timestamp",
  "level",
  "message",
  "logger",
  "request_id"
)

new_json_logger <- function(min_level = "info", logger_name = "kinetix-insight-service", sink_con = stdout()) {
  lvl <- tolower(min_level)
  if (!(lvl %in% names(log_level_ranks))) {
    stop(sprintf("unsupported log level: %s", min_level))
  }

  return(
    list(
      min_rank = unname(log_level_ranks[[lvl]]),
      logger_name = logger_name,
      sink_con = sink_con
    )
  )
}

log_event <- function(
  logger,
  level,
  message,
  request_id = "",
  fields = list()
) {
  lvl <- tolower(level)
  rank <- log_level_ranks[[lvl]]
  if (is.null(rank) || rank < logger$min_rank) {
    return(invisible(FALSE))
  }

  ts <- format(as.POSIXlt(Sys.time(), tz = "UTC"), "%Y-%m-%dT%H:%M:%OS3Z")
  payload <- list(
    timestamp = ts,
    level = lvl,
    message = as.character(message),
    logger = logger$logger_name,
    request_id = as.character(request_id)
  )

  if (length(fields) > 0L && !is.null(names(fields))) {
    for (nm in names(fields)) {
      if (nzchar(nm) && !(nm %in% reserved_log_keys)) {
        payload[[nm]] <- fields[[nm]]
      }
    }
  }

  line <- jsonlite::toJSON(
    payload,
    auto_unbox = TRUE,
    null = "null"
  )

  cat(line, "\n", sep = "", file = logger$sink_con)
  return(invisible(TRUE))
}
