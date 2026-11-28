convert_labelled_to_factor <- function(x) {
  if (haven::is.labelled(x)) {
    return(haven::as_factor(x, levels = "labels"))
  }
  x
}
