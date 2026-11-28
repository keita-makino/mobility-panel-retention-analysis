# Miles when the miles item is answered, otherwise kilometers converted to
# miles. Negative or non-finite entries count as missing.
convert_distance_to_miles <- function(miles, kilometers) {
  miles[!is.finite(miles) | miles < 0] <- NA_real_
  kilometers[!is.finite(kilometers) | kilometers < 0] <- NA_real_

  return(ifelse(is.na(miles), kilometers / 1.609344, miles))
}
