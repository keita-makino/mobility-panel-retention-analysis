fit_logit_models <- function(data, controls, travel_groups, models = CONFIG$LOGIT_SPECS$models) {
  if (!length(models) || anyDuplicated(models) || any(!models %in% names(CONFIG$LOGIT_SPECS$outcomes))) {
    stop("models must be a subset of A, B1 and B2.", call. = FALSE)
  }
  if (!is.list(travel_groups) || length(travel_groups) != 3L || !setequal(names(travel_groups), c("V", "S", "O")) ||
      any(lengths(travel_groups) == 0L)) {
    stop("Specify the agreed travel variables in groups V, S, and O.", call. = FALSE)
  }
  if (!length(controls)) stop("Specify the agreed control variables.", call. = FALSE)

  channel <- CONFIG$LOGIT_SPECS$variables$channel
  travel <- unlist(travel_groups, use.names = FALSE)
  predictors <- c(channel, controls, travel)
  if (anyDuplicated(predictors)) stop("Each predictor must occur in exactly one block.", call. = FALSE)

  result <- list()
  for (model in models) {
    sample <- get_logit_estimation_sample(data, model, predictors)
    null <- fit_logit(sample, character())
    fits <- list(
      M0 = fit_logit(sample, channel),
      M1 = fit_logit(sample, c(channel, controls)),
      M2 = fit_logit(sample, predictors)
    )
    log_likelihoods <- vapply(fits, function(fit) as.numeric(stats::logLik(fit)), numeric(1))
    fit_summary <- data.frame(
      specification = names(fits), log_likelihood = unname(log_likelihoods),
      mcfadden_r2 = unname(1 - log_likelihoods / as.numeric(stats::logLik(null))),
      n = nrow(sample$data), events = sum(sample$data[[sample$outcome]]),
      eligible_n = sample$eligible_n, excluded_missing_n = sample$excluded_missing_n,
      excluded_under_threshold_n = sample$excluded_under_threshold_n
    )
    covariance <- lapply(fits, compute_robust_covariance)
    coefficients <- lapply(names(fits), function(name) {
      beta <- stats::coef(fits[[name]])
      get_robust_table(names(beta), beta, diag(covariance[[name]]))
    })
    names(coefficients) <- names(fits)
    tests <- list(run_lr_test(fits$M2, fits$M1, "All travel"))
    for (group in names(travel_groups)) {
      reduced <- fit_logit(sample, setdiff(predictors, travel_groups[[group]]))
      tests[[length(tests) + 1L]] <- run_lr_test(fits$M2, reduced, group)
    }
    result[[model]] <- list(
      fit = fit_summary, missing_rule = sample$missing_rule,
      eligible_rows = sample$eligible_rows, used_rows = sample$used_rows,
      coefficients = coefficients,
      marginal_effects_pp = compute_marginal_effects(fits$M2, covariance$M2),
      likelihood_ratio_tests = do.call(rbind, tests)
    )
  }
  result
}
