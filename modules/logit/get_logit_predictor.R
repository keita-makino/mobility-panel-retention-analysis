get_logit_predictor <- function(x, variable) {
  x <- convert_labelled_to_factor(x)
  if (variable == "iv_working_or_studying") {
    if (is.numeric(x)) {
      x <- factor(
        x,
        levels = 1:2,
        labels = c("Neither working nor studying", "Working or studying")
      )
    }
    x <- as.character(x)
    x[is.na(x)] <- "missing"
    return(factor(x, levels = c("Neither working nor studying", "Working or studying", "missing")))
  }
  x
}
