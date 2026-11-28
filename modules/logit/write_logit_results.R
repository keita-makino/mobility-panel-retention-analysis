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
    `Sensitivity LR tests` = sensitivity$likelihood_ratio_tests,
    `Travel by return` = result$travel_comparison,
    `Predictions summary` = result$predictions$summary,
    `Predictions vs results` = result$predictions$detail
  )
  wb <- openxlsx::createWorkbook()
  # The formatted tables come first, in the order of the committee's list
  # (Table 1 is the status table, in its own workbook), then all models on
  # one sheet; the plain sheets keep the full numbers.
  only <- function(models) {
    subset <- result
    subset$models <- result$models[intersect(models, names(result$models))]
    subset
  }
  write_travel_comparison_table(wb, "Table 2 (travel by return)", result$travel_comparison)
  if ("A" %in% names(fits)) {
    write_logit_coefficient_table(
      wb, "Table 3 (Model A)", only("A"),
      marginal_effects = TRUE, lr_tests = FALSE,
      title = "Table 3. Model A, M0-M2: coefficients, robust t-statistics and M2 average marginal effects"
    )
  }
  if (any(c("B1", "B2") %in% names(fits))) {
    write_logit_coefficient_table(
      wb, "Table 4 (B1, B2)", only(c("B1", "B2")),
      specs = "M2", marginal_effects = TRUE, lr_tests = FALSE,
      title = "Table 4. Models B1 and B2, M2: coefficients, robust t-statistics and average marginal effects"
    )
    write_logit_coefficient_table(
      wb, "Table 4a (B1, B2 M0-M1)", only(c("B1", "B2")),
      specs = c("M0", "M1"), lr_tests = FALSE,
      title = "Table 4a (appendix). Models B1 and B2, M0 and M1: coefficients and robust t-statistics"
    )
  }
  write_logit_lr_table(wb, "Table 5 (LR tests)", result)
  if (!is.null(result$predictions)) {
    write_prediction_table(wb, "Table 6 (predictions)", result$predictions)
    write_prediction_detail_table(wb, "Table 6 detail", result$predictions)
  }
  write_logit_coefficient_table(wb, "Coefficients (table)", result)
  for (name in names(sheets)) {
    openxlsx::addWorksheet(wb, name)
    if (!is.null(sheets[[name]])) openxlsx::writeData(wb, name, sheets[[name]])
  }
  dir.create(dirname(output_path), recursive = TRUE, showWarnings = FALSE)
  openxlsx::saveWorkbook(wb, output_path, overwrite = overwrite)
  invisible(output_path)
}
