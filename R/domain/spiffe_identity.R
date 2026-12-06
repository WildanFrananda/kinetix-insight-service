parse_trust_domains <- function(raw_domains) {
  if (!is.character(raw_domains) || length(raw_domains) != 1L || is.na(raw_domains)) {
    return(character(0))
  }

  parts <- strsplit(raw_domains, ",", fixed = TRUE)[[1]]
  trimmed <- trimws(parts)
  valid <- trimmed[nzchar(trimmed)]
  return(unique(valid))
}

extract_spiffe_service <- function(peer_identity, trust_domains) {
  if (is.null(peer_identity) || length(peer_identity) == 0L || length(trust_domains) == 0L) {
    return("")
  }

  for (entry in peer_identity) {
    if (is.na(entry) || !nzchar(entry)) {
      next
    }

    for (domain in trust_domains) {
      prefix <- paste0("spiffe://", domain, "/service/")
      if (startsWith(entry, prefix)) {
        service_name <- substring(entry, nchar(prefix) + 1L)
        if (nzchar(service_name) && !grepl("/", service_name, fixed = TRUE)) {
          return(service_name)
        }
      }
    }
  }

  return("")
}
