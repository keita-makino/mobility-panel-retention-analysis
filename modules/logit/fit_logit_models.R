# M0 (channel), M1 (+ controls) and M2 (+ travel groups) for each model on
# one common sample, with robust coefficients, M2 average marginal effects
# and likelihood-ratio tests of all travel and of each travel group.
# Non-convergence and separation are recorded in fit_problems, not stopped
# on: the committee asked for them to be reported, not fixed.
fit_logit_models <- function(
  data,
  controls,
  travel_groups,
  models = CONFIG$LOGIT_SPECS$models
) {
  channel <- CONFIG$LOGIT_SPECS$variables$channel
  travel <- unlist(travel_groups, use.names = FALSE)
  predictors <- c(channel, controls, travel)
  if (anyDuplicated(predictors)) {
    stop("Each predictor must occur in exactly one block.", call. = FALSE)
  }

  result <- list()
  for (model in models) {
    sample <- get_logit_estimation_sample(data, model, predictors)
    null <- fit_logit(sample, character(), "record")
    fits <- list(
      M0 = fit_logit(sample, channel, "record"),
      M1 = fit_logit(sample, c(channel, controls), "record"),
      M2 = fit_logit(sample, predictors, "record")
    )

    # Fit statistics as Apollo defines them: LL at zero is every probability
    # at 0.5, LL with constants only is the intercept-only fit, and the
    # adjusted rho-squared against the constants does not count the one
    # constant.
    log_likelihoods <- vapply(
      fits,
      function(fit) as.numeric(stats::logLik(fit)),
      numeric(1)
    )
    parameters <- vapply(fits, function(fit) length(stats::coef(fit)), integer(1))
    n <- nrow(sample$data)
    ll_zero <- n * log(0.5)
    ll_constants <- as.numeric(stats::logLik(null))
    fit_summary <- data.frame(
      specification = names(fits),
      parameters = unname(parameters),
      ll_zero = ll_zero,
      ll_constants = ll_constants,
      log_likelihood = unname(log_likelihoods),
      rho2_zero = unname(1 - log_likelihoods / ll_zero),
      adj_rho2_zero = unname(1 - (log_likelihoods - parameters) / ll_zero),
      mcfadden_r2 = unname(1 - log_likelihoods / ll_constants),
      adj_rho2_constants = unname(1 - (log_likelihoods - parameters + 1) / ll_constants),
      aic = unname(-2 * log_likelihoods + 2 * parameters),
      bic = unname(-2 * log_likelihoods + parameters * log(n)),
      n = n,
      events = sum(sample$data[[sample$outcome]]),
      eligible_n = sample$eligible_n,
      excluded_missing_n = sample$excluded_missing_n,
      excluded_under_threshold_n = sample$excluded_under_threshold_n,
      fit_problems = unname(vapply(fits, `[[`, character(1), "fit_problems")),
      levels_without_cases = if (length(sample$levels_without_cases)) {
        paste(sample$levels_without_cases, collapse = "; ")
      } else {
        "none"
      }
    )

    covariance <- lapply(fits, compute_robust_covariance)
    coefficients <- lapply(names(fits), function(name) {
      beta <- stats::coef(fits[[name]])
      get_robust_table(names(beta), beta, diag(covariance[[name]]))
    })
    names(coefficients) <- names(fits)

    # Each test also gives the fit problems of its reduced model.
    tests <- list(
      cbind(
        run_lr_test(fits$M2, fits$M1, "All travel"),
        reduced_fit_problems = fits$M1$fit_problems
      )
    )
    for (group in names(travel_groups)) {
      reduced <- fit_logit(sample, setdiff(predictors, travel_groups[[group]]), "record")
      tests[[length(tests) + 1L]] <- cbind(
        run_lr_test(fits$M2, reduced, group),
        reduced_fit_problems = reduced$fit_problems
      )
    }

    result[[model]] <- list(
      fit = fit_summary,
      missing_rule = sample$missing_rule,
      eligible_rows = sample$eligible_rows,
      used_rows = sample$used_rows,
      coefficients = coefficients,
      marginal_effects_pp = adjust_p_values(
        compute_marginal_effects(fits$M2, covariance$M2),
        travel
      ),
      likelihood_ratio_tests = do.call(rbind, tests)
    )
  }

  return(result)
}
