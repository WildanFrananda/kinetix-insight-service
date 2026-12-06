new_parsed_address <- function(
  street = "",
  number = "",
  rt = "",
  rw = "",
  village = "",
  district = "",
  city = "",
  province = "",
  postal_code = ""
) {
  fields <- list(
    street = street,
    number = number,
    rt = rt,
    rw = rw,
    village = village,
    district = district,
    city = city,
    province = province,
    postal_code = postal_code
  )

  for (nm in names(fields)) {
    val <- fields[[nm]]
    if (!is.character(val) || length(val) != 1L || is.na(val)) {
      stop(sprintf("parsed_address field '%s' must be a non-NA scalar string", nm))
    }
  }

  return(
    structure(
      fields,
      class = "parsed_address"
    )
  )
}
