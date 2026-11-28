# Two cut points that split `x` into three nonempty tertiles.
get_tertile_breaks <- function(x) {
  x <- x[is.finite(x)]
  if (length(unique(x)) < 3L) {
    stop("Tertiles need at least three distinct values.", call. = FALSE)
  }

  breaks <- stats::quantile(x, c(1 / 3, 2 / 3), names = FALSE)
  if (diff(breaks) <= 0 || length(unique(cut(x, c(-Inf, breaks, Inf)))) < 3L) {
    stop("Ties prevent three nonempty tertiles. Supply agreed cut points.", call. = FALSE)
  }

  return(breaks)
}
