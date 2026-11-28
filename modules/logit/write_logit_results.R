# One row per sensitivity fit, and their marginal effects and
# likelihood-ratio tests stacked.
get_logit_sensitivity_tables <- function(sensitivities) {
  summary <- list()
  effects <- list()
  tests <- list()
  for (check in names(sensitivities)) {
    entry <- sensitivities[[check]]
    if (!is.null(entry$status)) {
      summary[[length(summary) + 1L]] <- data.frame(check,
        model = NA_character_, n = NA_real_, events = NA_real_,
        log_likelihood = NA_real_, status = entry$status
      )
      next
    }
    for (model in names(entry)) {
      fit <- entry[[model]]
      if (!is.null(fit$status)) {
        summary[[length(summary) + 1L]] <- data.frame(check, model,
          n = NA_real_, events = NA_real_,
          log_likelihood = NA_real_, status = fit$status
        )
        next
      }
      summary[[length(summary) + 1L]] <- data.frame(check, model,
        n = fit$n, events = fit$events,
        log_likelihood = fit$log_likelihood, status = "fitted"
      )
      effects[[length(effects) + 1L]] <- cbind(
        check = check,
        model = model,
        fit$marginal_effects_pp
      )
      tests[[length(tests) + 1L]] <- cbind(
        check = check,
        model = model,
        fit$likelihood_ratio_tests
      )
    }
  }
  list(
    summary = do.call(rbind, summary),
    marginal_effects_pp = do.call(rbind, effects),
    likelihood_ratio_tests = do.call(rbind, tests)
  )
}

write_logit_results <- function(result, output_path, overwrite = FALSE) {
  if (file.exists(output_path) && !overwrite) {
    stop("Output workbook exists. Set overwrite = TRUE to replace it.", call. = FALSE)
  }
  fits <- result$models
  # One table over the models, with a model column first.
  stack <- function(f) {
    do.call(rbind, lapply(names(fits), function(model) {
      cbind(model = model, f(fits[[model]]))
    }))
  }
  coefficients <- stack(function(fit) {
    do.call(rbind, lapply(names(fit$coefficients), function(spec) {
      cbind(specification = spec, fit$coefficients[[spec]])
    }))
  })
  sensitivity <- get_logit_sensitivity_tables(result$sensitivities)
  sheets <- list(
    Specification = result$specification,
    `Sample flow` = result$sample_flow,
    `Missing rule` = result$missing_rule,
    Fit = stack(function(fit) fit$fit),
    Coefficients = coefficients,
    `Marginal effects (M2)` = stack(function(fit) fit$marginal_effects_pp),
    `LR tests (M2)` = stack(function(fit) fit$likelihood_ratio_tests),
    `Sensitivity fits` = sensitivity$summary,
    `Sensitivity AMEs` = sensitivity$marginal_effects_pp,
    `Sensitivity LR tests` = sensitivity$likelihood_ratio_tests
  )
  wb <- openxlsx::createWorkbook()
  # The formatted table comes first; the plain sheets keep the full numbers.
  write_logit_coefficient_table(wb, "Coefficients (table)", result)
  for (name in names(sheets)) {
    openxlsx::addWorksheet(wb, name)
    if (!is.null(sheets[[name]])) openxlsx::writeData(wb, name, sheets[[name]])
  }
  dir.create(dirname(output_path), recursive = TRUE, showWarnings = FALSE)
  openxlsx::saveWorkbook(wb, output_path, overwrite = overwrite)
  invisible(output_path)
}
