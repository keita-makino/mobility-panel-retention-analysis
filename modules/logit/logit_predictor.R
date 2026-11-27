logit_factor <- function(x) {
  if (haven::is.labelled(x)) {
    return(haven::as_factor(x, levels = "labels"))
  }
  x
}

logit_predictor <- function(x, variable) {
  x <- logit_factor(x)
  if (variable == "iv_working_or_studying") {
    if (is.numeric(x)) x <- factor(x, levels = 1:2, labels = c("Neither working nor studying", "Working or studying"))
    x <- as.character(x)
    x[is.na(x)] <- "missing"
    return(factor(x, levels = c("Neither working nor studying", "Working or studying", "missing")))
  }
  x
}

logit_eligible_rows <- function(data) {
  data$eligible_logit %in% TRUE
}
