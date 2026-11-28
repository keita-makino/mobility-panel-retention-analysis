# The higher of two categories coded 0 to `highest`. With one item missing,
# the maximum is known only if the other item already has the highest
# category.
get_pair_max <- function(a, b, highest) {
  a[!a %in% 0:highest] <- NA_real_
  b[!b %in% 0:highest] <- NA_real_
  result <- pmax(a, b)
  result[a %in% highest | b %in% highest] <- highest

  return(result)
}
