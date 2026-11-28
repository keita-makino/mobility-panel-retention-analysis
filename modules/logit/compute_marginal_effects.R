compute_marginal_effects <- function(fit, covariance) {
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
      contrasts.arg = fit$contrasts, xlev = fit$xlevels
    )
  }
  for (variable in predictors) {
    if (is.factor(data[[variable]])) {
      population <- data
      work_terms <- CONFIG$LOGIT_SPECS$worker_only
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
        level_gradient <- colMeans(level_design * (level_p * (1 - level_p)))
        gradients[[length(gradients) + 1L]] <- level_gradient - base_gradient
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
  get_robust_table(names_out, effects, variance, scale = 100)
}
