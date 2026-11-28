fit_logit <- function(sample, terms) {
  formula <- stats::reformulate(if (length(terms)) terms else "1", response = sample$outcome)
  factors <- names(Filter(is.factor, sample$data[terms]))
  contrasts <- setNames(rep(list("contr.treatment"), length(factors)), factors)
  fit <- stats::glm(formula,
    data = sample$data, family = stats::binomial(),
    na.action = stats::na.fail, contrasts = contrasts
  )
  if (!fit$converged || fit$boundary) {
    stop("Logit did not converge to an interior solution.", call. = FALSE)
  }
  aliased <- names(stats::coef(fit))[is.na(stats::coef(fit))]
  if (length(aliased)) {
    stop(
      "Rank-deficient logit specification. Aliased coefficients: ",
      paste(aliased, collapse = ", "),
      call. = FALSE
    )
  }
  fit
}
