compute_robust_covariance <- function(fit) {
  # HC0 sandwich for an unweighted binary logit with independent respondents.
  design <- stats::model.matrix(fit)
  p <- stats::fitted(fit)
  scores <- design * stats::residuals(fit, type = "response")
  information <- crossprod(design, design * (p * (1 - p)))
  inverse_information <- chol2inv(chol(information))
  inverse_information %*% crossprod(scores) %*% inverse_information
}
