# A binary logit of the sample's outcome on `terms`. With on_problem = "stop"
# it stops unless glm converges to an interior solution. With "record" it
# keeps the estimates and lists the problems in fit$fit_problems ("none" when
# there are none): not converged, a boundary solution, fitted probabilities
# numerically 0 or 1 (glm's separation warning, with the number of cases) and
# any other glm warning. Aliased coefficients always stop.
fit_logit <- function(sample, terms, on_problem = c("stop", "record")) {
  on_problem <- match.arg(on_problem)
  formula <- stats::reformulate(if (length(terms)) terms else "1", response = sample$outcome)
  factors <- names(Filter(is.factor, sample$data[terms]))
  contrasts <- setNames(rep(list("contr.treatment"), length(factors)), factors)
  warnings <- character()
  fit <- withCallingHandlers(
    stats::glm(formula,
      data = sample$data, family = stats::binomial(),
      na.action = stats::na.fail, contrasts = contrasts
    ),
    warning = function(w) {
      warnings <<- c(warnings, conditionMessage(w))
      if (on_problem == "record") invokeRestart("muffleWarning")
    }
  )
  if (on_problem == "stop" && (!fit$converged || fit$boundary)) {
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

  # glm.fit warns when a fitted probability is within 10 machine epsilons of
  # 0 or 1; the three warnings below are covered by the flags and the count.
  eps <- 10 * .Machine$double.eps
  p <- stats::fitted(fit)
  extreme <- sum(p < eps | p > 1 - eps)
  covered <- c(
    "glm.fit: algorithm did not converge",
    "glm.fit: algorithm stopped at boundary value",
    "glm.fit: fitted probabilities numerically 0 or 1 occurred"
  )
  problems <- c(
    if (!fit$converged) "not converged",
    if (fit$boundary) "boundary solution",
    if (extreme > 0) sprintf("fitted probabilities numerically 0 or 1 (%d cases)", extreme),
    unique(setdiff(warnings, covered))
  )
  fit$fit_problems <- if (length(problems)) paste(problems, collapse = "; ") else "none"
  fit
}
