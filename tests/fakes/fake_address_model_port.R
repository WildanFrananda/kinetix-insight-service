new_unready_address_model_fake <- function() {
  return(
    list(
      is_ready = function() {
        return(FALSE)
      },
      descriptor = function() {
        return(NULL)
      },
      parse_tokens = function(tokens) {
        stop("unready fake cannot parse tokens")
      }
    )
  )
}

new_ready_address_model_fake <- function(
  model_id = "indonesian-address-crf",
  model_version = "1.0.0",
  commit_sha = "0123456789abcdef0123456789abcdef01234567",
  parsed = NULL,
  confidence = 0.92
) {
  desc <- new_model_descriptor(
    model_id = model_id,
    model_version = model_version,
    format = "crfsuite",
    commit_sha = commit_sha
  )

  resolved_parsed <- if (is.null(parsed)) {
    new_parsed_address(
      street = "Jl. Mawar",
      number = "12",
      rt = "003",
      rw = "005",
      village = "Menteng",
      district = "Menteng",
      city = "Jakarta Pusat",
      province = "DKI Jakarta",
      postal_code = "10310"
    )
  } else {
    parsed
  }

  return(
    list(
      is_ready = function() {
        return(TRUE)
      },
      descriptor = function() {
        return(desc)
      },
      parse_tokens = function(tokens) {
        return(
          list(
            parsed = resolved_parsed,
            confidence = confidence
          )
        )
      }
    )
  )
}
