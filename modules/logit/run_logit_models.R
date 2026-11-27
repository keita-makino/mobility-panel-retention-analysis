# Entry point for the Chapter 3 logits: Models A and B2 (B1 waits for the
# committee). Reads the predictor blocks from settings/logit_variables.R, fits
# M0-M2 with robust SEs, average marginal effects and likelihood-ratio tests,
# runs the S1-S3 sensitivities and writes every table to one workbook.
#
# Usage (real estimation needs the user's authorization):
#   result <- run_logit_models(database)

LOGIT_CHANNELS <- c("OP", "Convenience", "Mail-online")

# Controls and travel groups V, S and O by the `group` field. A zero-filled
# predictor is followed by its missing dummy (see LOGIT_ZERO_FILL).
logit_model_predictors <- function(variables = read_logit_variables()) {
  groups <- vapply(variables, function(spec) spec$group, character(1))
  controls <- names(groups)[groups == "control"]
  for (variable in intersect(names(LOGIT_ZERO_FILL), controls)) {
    controls <- append(controls, unname(LOGIT_ZERO_FILL[[variable]]), after = match(variable, controls))
  }
  travel_groups <- lapply(c(V = "V", S = "S", O = "O"), function(group) names(groups)[groups == group])
  list(controls = controls, travel_groups = travel_groups)
}

# Eligible respondents, those dropped for missing values, and the estimation
# sample with its events: in total, by channel and (Model A) by consent.
logit_sample_flow <- function(data, fits) {
  channel <- as.character(logit_factor(data$logit_channel))
  consent <- as.vector(as.logical(haven::zap_labels(data$C)))
  outcomes <- c(A = "R_all", B1 = "C", B2 = "R")
  rows <- lapply(names(fits), function(model) {
    eligible <- fits[[model]]$eligible_rows
    used <- fits[[model]]$used_rows
    event <- as.vector(as.logical(haven::zap_labels(data[[outcomes[[model]]]]))) %in% TRUE
    groups <- c(list(Total = rep(TRUE, nrow(data))),
                setNames(lapply(LOGIT_CHANNELS, function(ch) channel %in% ch), LOGIT_CHANNELS))
    if (model == "A") {
      groups$Consented <- consent %in% TRUE
      groups$`Not consented` <- consent %in% FALSE
    }
    do.call(rbind, lapply(names(groups), function(group) {
      g <- groups[[group]]
      data.frame(model, group, eligible = sum(eligible & g), dropped_missing = sum(eligible & !used & g),
                 estimation_n = sum(used & g), events = sum(used & g & event))
    }))
  })
  do.call(rbind, rows)
}

logit_sensitivity_tables <- function(sensitivities) {
  summary <- list()
  effects <- list()
  for (check in names(sensitivities)) {
    entry <- sensitivities[[check]]
    if (!is.null(entry$status)) {
      summary[[length(summary) + 1L]] <- data.frame(check, model = NA_character_, n = NA_real_, events = NA_real_,
                                                    log_likelihood = NA_real_, status = entry$status)
      next
    }
    for (model in names(entry)) {
      fit <- entry[[model]]
      if (!is.null(fit$status)) {
        summary[[length(summary) + 1L]] <- data.frame(check, model, n = NA_real_, events = NA_real_,
                                                      log_likelihood = NA_real_, status = fit$status)
        next
      }
      summary[[length(summary) + 1L]] <- data.frame(check, model, n = fit$n, events = fit$events,
                                                    log_likelihood = fit$log_likelihood, status = "fitted")
      effects[[length(effects) + 1L]] <- cbind(check = check, model = model, fit$marginal_effects_pp)
    }
  }
  list(summary = do.call(rbind, summary), marginal_effects_pp = do.call(rbind, effects))
}

write_logit_results <- function(result, output_path, overwrite = FALSE, variables = read_logit_variables()) {
  if (file.exists(output_path) && !overwrite) {
    stop("Output workbook exists. Set overwrite = TRUE to replace it.", call. = FALSE)
  }
  fits <- result$models
  stack <- function(f) do.call(rbind, lapply(names(fits), function(model) cbind(model = model, f(fits[[model]]))))
  coefficients <- stack(function(fit) {
    do.call(rbind, lapply(names(fit$coefficients), function(spec) {
      cbind(specification = spec, fit$coefficients[[spec]])
    }))
  })
  sensitivity <- logit_sensitivity_tables(result$sensitivities)
  sheets <- list(
    Specification = result$specification,
    `Sample flow` = result$sample_flow,
    `Missing rule` = result$missing_rule,
    Fit = stack(function(fit) fit$fit),
    Coefficients = coefficients,
    `Marginal effects (M2)` = stack(function(fit) fit$marginal_effects_pp),
    `LR tests (M2)` = stack(function(fit) fit$likelihood_ratio_tests),
    `Sensitivity fits` = sensitivity$summary,
    `Sensitivity AMEs` = sensitivity$marginal_effects_pp
  )
  wb <- openxlsx::createWorkbook()
  # The formatted table comes first; the plain sheets keep the full numbers.
  write_logit_coefficient_table(wb, "Coefficients (table)", result, variables)
  for (name in names(sheets)) {
    openxlsx::addWorksheet(wb, name)
    if (!is.null(sheets[[name]])) openxlsx::writeData(wb, name, sheets[[name]])
  }
  dir.create(dirname(output_path), recursive = TRUE, showWarnings = FALSE)
  openxlsx::saveWorkbook(wb, output_path, overwrite = overwrite)
  invisible(output_path)
}

run_logit_models <- function(
  data,
  output_path = file.path("dist", "logit_results",
                          paste0(format(Sys.time(), "%Y-%m-%d_%H-%M-%S"), "_logit_results.xlsx")),
  overwrite = FALSE,
  models = c("A", "B2"),
  variables = read_logit_variables()
) {
  spec <- logit_model_predictors(variables)
  specification <- data.frame(
    variable = c("logit_channel", spec$controls, unlist(spec$travel_groups, use.names = FALSE)),
    block = c("channel (M0)", rep("controls (M1)", length(spec$controls)),
              paste0("travel ", rep(names(spec$travel_groups), lengths(spec$travel_groups)), " (M2)"))
  )
  fits <- fit_logit_models(data, spec$controls, spec$travel_groups, models)
  sensitivities <- fit_logit_sensitivities(data, spec$controls, spec$travel_groups)
  result <- list(
    specification = specification,
    models = fits,
    sensitivities = sensitivities,
    sample_flow = logit_sample_flow(data, fits),
    missing_rule = fits[[1]]$missing_rule
  )
  write_logit_results(result, output_path, overwrite, variables)
  message("Logit results written: ", output_path)
  invisible(result)
}
