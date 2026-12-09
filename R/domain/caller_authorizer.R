parse_allow_list <- function(raw_value) {
  if (!is.character(raw_value) || length(raw_value) != 1L || is.na(raw_value)) {
    return(new_allow_list(list(), "allow list must be a non-empty string"))
  }

  entries <- trimws(strsplit(raw_value, ",", fixed = TRUE)[[1]])
  entries <- entries[nzchar(entries)]
  if (length(entries) == 0L) {
    return(new_allow_list(list(), "the allow list names no peer"))
  }

  scopes <- list()
  errors <- character(0)

  for (idx in seq_along(entries)) {
    entry <- entries[[idx]]
    at_pos <- regexpr("@", entry, fixed = TRUE)[[1]]
    if (at_pos < 1L) {
      errors <- c(
        errors,
        sprintf("KINETIX_GRPC_ALLOWED_CALLERS entry #%d must narrow scope with peer@service/method", idx)
      )
      next
    }

    peer <- trimws(substr(entry, 1L, at_pos - 1L))
    scope <- trimws(sub("^/+", "", trimws(substring(entry, at_pos + 1L))))

    if (!nzchar(peer)) {
      errors <- c(
        errors,
        sprintf("KINETIX_GRPC_ALLOWED_CALLERS entry #%d names no peer", idx)
      )
      next
    }

    if (!nzchar(scope)) {
      errors <- c(
        errors,
        sprintf("KINETIX_GRPC_ALLOWED_CALLERS entry #%d names no scope after '@'", idx)
      )
      next
    }

    existing <- scopes[[peer]]
    if (is.null(existing)) {
      scopes[[peer]] <- scope
    } else {
      scopes[[peer]] <- unique(c(existing, scope))
    }
  }

  return(new_allow_list(scopes = scopes, errors = errors))
}

caller_permits <- function(allow_list, peer, full_method) {
  if (!inherits(allow_list, "allow_list") || !isTRUE(allow_list@ok)) {
    return(FALSE)
  }

  if (!is.character(peer) || length(peer) != 1L || !nzchar(peer)) {
    return(FALSE)
  }

  if (!is.character(full_method) || length(full_method) != 1L || !nzchar(full_method)) {
    return(FALSE)
  }

  granted <- allow_list@scopes[[peer]]
  if (is.null(granted)) {
    return(FALSE)
  }

  method_path <- sub("^/+", "", full_method)
  slash_pos <- regexpr("/", method_path, fixed = TRUE)[[1]]
  service_name <- if (slash_pos > 0L) substr(method_path, 1L, slash_pos - 1L) else method_path

  if (service_name %in% c("grpc.health.v1.Health", "grpc.reflection.v1.ServerReflection")) {
    return(TRUE)
  }

  return((method_path %in% granted) || (service_name %in% granted))
}

allow_list_peers <- function(allow_list) {
  if (!inherits(allow_list, "allow_list")) {
    return(character(0))
  }

  nms <- names(allow_list@scopes)
  if (is.null(nms)) {
    return(character(0))
  }

  return(sort(nms))
}
