# Lower case with all whitespace removed; blanks become NA.
normalize_email <- function(x) {
  x <- tolower(gsub("[[:space:]]", "", as.character(x)))
  x[is.na(x) | !nzchar(x)] <- NA_character_

  return(x)
}
