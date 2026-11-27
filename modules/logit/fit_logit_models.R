# Committee rule (2026-11-26): a predictor with under 1% missing among the
# eligible first-timers drops those cases from every model, so M0, M1 and M2
# share one sample; 1% or more keeps its "missing" category. A numeric
# predictor or a factor without a "missing" category always drops its missing
# cases. Shares use all eligible first-timers, whatever the model or subset.
# Exception (committee, 2026-11-26): a numeric predictor named here is set to 0
# when missing and enters with its 0/1 missing dummy, so no case is dropped.
LOGIT_ZERO_FILL <- c(logit_income = "logit_income_missing")

logit_missing_rule <- function(data, predictors, threshold = 0.01) {
  empty <- data.frame(variable = character(), eligible_n = integer(), n_missing = integer(),
                      percent_missing = numeric(), treatment = character())
  if (!length(predictors)) return(empty)
  logit_require_columns(data, predictors)
  eligible <- logit_eligible_rows(data)
  rows <- lapply(predictors, function(variable) {
    x <- logit_predictor(data[[variable]][eligible], variable)
    numeric_value <- is.numeric(x) && !is.factor(x)
    missing <- if (numeric_value) !is.finite(x) else is.na(x) | x %in% "missing"
    share <- if (length(x)) mean(missing) else NA_real_
    treatment <- if (!any(missing)) {
      "none missing"
    } else if (variable %in% names(LOGIT_ZERO_FILL)) {
      "set to 0 with missing dummy"
    } else if (share < threshold) {
      "drop (under threshold)"
    } else if (!numeric_value && "missing" %in% levels(x)) {
      "keep missing category"
    } else {
      "drop (no missing category)"
    }
    data.frame(variable, eligible_n = length(x), n_missing = sum(missing),
               percent_missing = 100 * share, treatment)
  })
  rbind(empty, do.call(rbind, rows))
}

get_logit_estimation_sample <- function(data, model, predictors, keep = rep(TRUE, nrow(data))) {
  model <- match.arg(model, c("A", "B1", "B2"))
  outcome <- c(A = "R_all", B1 = "C", B2 = "R")[[model]]
  columns <- c(outcome, predictors)
  logit_require_columns(data, c("logit_first_time", "C", columns))
  eligible <- logit_eligible_rows(data) & keep %in% TRUE
  if (model == "B2") eligible <- eligible & data$C %in% TRUE

  missing_rule <- logit_missing_rule(data, predictors)
  drop_missing <- missing_rule$variable[missing_rule$treatment == "drop (under threshold)"]
  zero_fill <- LOGIT_ZERO_FILL[names(LOGIT_ZERO_FILL) %in% predictors]
  if (any(!zero_fill %in% predictors)) {
    stop("Add the missing dummy for: ", paste(names(zero_fill)[!zero_fill %in% predictors], collapse = ", "),
         call. = FALSE)
  }
  values <- data[columns]
  values[predictors] <- lapply(predictors, function(variable) {
    x <- logit_predictor(values[[variable]], variable)
    if (is.logical(x) || is.character(x)) x <- factor(x)
    if (variable %in% drop_missing) x[x %in% "missing"] <- NA
    x
  })
  for (variable in names(zero_fill)) {
    dummy <- zero_fill[[variable]]
    missing <- !is.finite(values[[variable]])
    stored <- as.vector(as.logical(haven::zap_labels(data[[dummy]])))
    if (anyNA(stored) || any(stored != missing)) {
      stop(dummy, " does not match the missing values of ", variable, ". Rebuild the database.", call. = FALSE)
    }
    values[[variable]][missing] <- 0
    values[[dummy]] <- factor(missing, levels = c(FALSE, TRUE))
  }
  under_threshold <- Reduce(`|`, lapply(values[drop_missing], is.na), rep(FALSE, nrow(values)))
  usable <- stats::complete.cases(values)
  for (x in values) {
    if (is.numeric(x)) usable <- usable & is.finite(x)
  }
  sample <- droplevels(values[eligible & usable, , drop = FALSE])
  if (!setequal(unique(sample[[outcome]]), c(FALSE, TRUE))) {
    stop("Model ", model, " needs both outcome levels in its common estimation sample.", call. = FALSE)
  }
  reference_levels <- c(logit_channel = "OP", iv_age = "35-54", iv_education = "Bachelor",
                        logit_transit = "less_than_monthly",
                        setNames(logit_work_references, paste0("logit_", names(logit_work_references))))
  for (name in intersect(names(reference_levels), predictors)) {
    reference <- reference_levels[[name]]
    if (!reference %in% sample[[name]]) {
      stop("Model ", model, " has no ", reference, " observations for ", name,
           " in its common estimation sample.", call. = FALSE)
    }
    sample[[name]] <- stats::relevel(sample[[name]], ref = reference)
  }
  single_level <- vapply(sample[predictors], function(x) length(unique(x)) < 2L, logical(1))
  if (any(single_level)) {
    stop("Model ", model, " has constant predictors: ", paste(names(single_level)[single_level], collapse = ", "),
         call. = FALSE)
  }
  # The row masks serve aggregate sample-flow tables only.
  list(data = sample, outcome = outcome, eligible_n = sum(eligible), excluded_missing_n = sum(eligible & !usable),
       excluded_under_threshold_n = sum(eligible & under_threshold), missing_rule = missing_rule,
       eligible_rows = eligible, used_rows = eligible & usable)
}

fit_logit <- function(sample, terms) {
  formula <- stats::reformulate(if (length(terms)) terms else "1", response = sample$outcome)
  factors <- names(Filter(is.factor, sample$data[terms]))
  contrasts <- setNames(rep(list("contr.treatment"), length(factors)), factors)
  fit <- stats::glm(formula, data = sample$data, family = stats::binomial(),
                    na.action = stats::na.fail, contrasts = contrasts)
  if (!fit$converged || fit$boundary) {
    stop("Logit did not converge to an interior solution.", call. = FALSE)
  }
  aliased <- names(stats::coef(fit))[is.na(stats::coef(fit))]
  if (length(aliased)) {
    stop("Rank-deficient logit specification. Aliased coefficients: ", paste(aliased, collapse = ", "),
         call. = FALSE)
  }
  fit
}

logit_robust_covariance <- function(fit) {
  # HC0 sandwich for an unweighted binary logit with independent respondents.
  design <- stats::model.matrix(fit)
  p <- stats::fitted(fit)
  scores <- design * stats::residuals(fit, type = "response")
  information <- crossprod(design, design * (p * (1 - p)))
  inverse_information <- chol2inv(chol(information))
  inverse_information %*% crossprod(scores) %*% inverse_information
}

logit_robust_table <- function(term, effect, variance, scale = 1) {
  se <- scale * sqrt(pmax(variance, 0))
  estimate <- scale * effect
  critical <- stats::qnorm(0.975)
  data.frame(
    term = unname(term), estimate = unname(estimate), robust_se = unname(se),
    conf_low = unname(estimate - critical * se), conf_high = unname(estimate + critical * se),
    p_value = unname(2 * stats::pnorm(-abs(estimate / se)))
  )
}

logit_marginal_effects <- function(fit, covariance) {
  data <- stats::model.frame(fit)
  design <- stats::model.matrix(fit)
  beta <- stats::coef(fit)
  p <- stats::fitted(fit)
  weight <- p * (1 - p)
  predictors <- attr(stats::terms(fit), "term.labels")
  names_out <- character()
  effects <- numeric()
  gradients <- list()

  # The models are additive. Factor effects compare predicted probabilities
  # for each category with its reference on the same rows.
  design_at <- function(changed, variable, level) {
    changed[[variable]] <- factor(rep(level, nrow(changed)), levels = fit$xlevels[[variable]])
    stats::model.matrix(stats::delete.response(stats::terms(fit)), changed,
                        contrasts.arg = fit$contrasts, xlev = fit$xlevels)
  }
  for (variable in predictors) {
    if (is.factor(data[[variable]])) {
      population <- data
      work_terms <- paste0("logit_", names(logit_work_references))
      if ("iv_working_or_studying" %in% predictors && variable %in% work_terms) {
        population <- data[data$iv_working_or_studying == "Working or studying", , drop = FALSE]
      }
      if (variable == "iv_working_or_studying") {
        # Compare work statuses at the common zero on all worker-only dummies.
        for (term in intersect(work_terms, predictors)) {
          population[[term]][] <- fit$xlevels[[term]][1]
        }
      }
      levels <- fit$xlevels[[variable]]
      base_design <- design_at(population, variable, levels[1])
      base_p <- stats::plogis(drop(base_design %*% beta))
      base_gradient <- colMeans(base_design * (base_p * (1 - base_p)))
      for (level in levels[-1L]) {
        level_design <- design_at(population, variable, level)
        level_p <- stats::plogis(drop(level_design %*% beta))
        names_out <- c(names_out, paste0(variable, ": ", level, " vs ", levels[1]))
        effects <- c(effects, mean(level_p - base_p))
        gradients[[length(gradients) + 1L]] <- colMeans(level_design * (level_p * (1 - level_p))) - base_gradient
      }
    } else {
      slope <- beta[[variable]]
      gradient <- slope * colMeans(design * (weight * (1 - 2 * p)))
      gradient[variable] <- gradient[variable] + mean(weight)
      names_out <- c(names_out, variable)
      effects <- c(effects, slope * mean(weight))
      gradients[[length(gradients) + 1L]] <- gradient
    }
  }
  jacobian <- do.call(rbind, gradients)
  variance <- rowSums((jacobian %*% covariance) * jacobian)
  logit_robust_table(names_out, effects, variance, scale = 100)
}

logit_likelihood_ratio <- function(full, reduced, comparison) {
  full_ll <- stats::logLik(full)
  reduced_ll <- stats::logLik(reduced)
  df <- attr(full_ll, "df") - attr(reduced_ll, "df")
  statistic <- max(0, 2 * as.numeric(full_ll - reduced_ll))
  data.frame(comparison, statistic, df, p_value = stats::pchisq(statistic, df, lower.tail = FALSE))
}

# B1 waits for the committee (2026-11-26), so the default fits A and B2 only.
fit_logit_models <- function(data, controls, travel_groups, models = c("A", "B2")) {
  if (!length(models) || anyDuplicated(models) || any(!models %in% c("A", "B1", "B2"))) {
    stop("models must be a subset of A, B1 and B2.", call. = FALSE)
  }
  if (!is.list(travel_groups) || length(travel_groups) != 3L || !setequal(names(travel_groups), c("V", "S", "O")) ||
      any(lengths(travel_groups) == 0L)) {
    stop("Specify the agreed travel variables in groups V, S, and O.", call. = FALSE)
  }
  if (!length(controls)) stop("Specify the agreed control variables.", call. = FALSE)

  channel <- "logit_channel"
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
    covariance <- lapply(fits, logit_robust_covariance)
    coefficients <- lapply(names(fits), function(name) {
      beta <- stats::coef(fits[[name]])
      logit_robust_table(names(beta), beta, diag(covariance[[name]]))
    })
    names(coefficients) <- names(fits)
    tests <- list(logit_likelihood_ratio(fits$M2, fits$M1, "All travel"))
    for (group in names(travel_groups)) {
      reduced <- fit_logit(sample, setdiff(predictors, travel_groups[[group]]))
      tests[[length(tests) + 1L]] <- logit_likelihood_ratio(fits$M2, reduced, group)
    }
    result[[model]] <- list(
      fit = fit_summary, missing_rule = sample$missing_rule,
      eligible_rows = sample$eligible_rows, used_rows = sample$used_rows,
      coefficients = coefficients,
      marginal_effects_pp = logit_marginal_effects(fits$M2, covariance$M2),
      likelihood_ratio_tests = do.call(rbind, tests)
    )
  }
  result
}
