parsed_address_class <- S7::new_class(
  "parsed_address",
  package = NULL,
  properties = list(
    street = S7::class_character,
    number = S7::class_character,
    rt = S7::class_character,
    rw = S7::class_character,
    village = S7::class_character,
    district = S7::class_character,
    city = S7::class_character,
    province = S7::class_character,
    postal_code = S7::class_character
  ),
  validator = function(self) {
    fields <- list(
      street = self@street,
      number = self@number,
      rt = self@rt,
      rw = self@rw,
      village = self@village,
      district = self@district,
      city = self@city,
      province = self@province,
      postal_code = self@postal_code
    )
    for (nm in names(fields)) {
      val <- fields[[nm]]
      if (length(val) != 1L || is.na(val)) {
        return(sprintf("parsed_address field '%s' must be a non-NA scalar string", nm))
      }
    }
    return(NULL)
  }
)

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
  return(
    parsed_address_class(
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
  )
}
