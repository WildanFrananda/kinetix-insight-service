normalize_address_text <- function(raw_address) {
  if (!is.character(raw_address) || length(raw_address) != 1L || is.na(raw_address)) {
    return("")
  }

  collapsed <- gsub("[[:space:]]+", " ", trimws(raw_address))
  return(collapsed)
}

tokenize_address <- function(raw_address) {
  cleaned <- normalize_address_text(raw_address)
  if (!nzchar(cleaned)) {
    return(character(0))
  }

  spaced <- gsub("([,/\\-])", " \\1 ", cleaned)
  tokens <- strsplit(trimws(gsub("[[:space:]]+", " ", spaced)), " ", fixed = TRUE)[[1]]
  return(tokens[nzchar(tokens)])
}
