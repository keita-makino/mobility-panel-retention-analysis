# Chapter 3 logits: Models A, B1 (convenience and mail-online only) and B2,
# each as M0 (channel), M1 (+ controls) and M2 (+ travel groups V, S and O),
# with robust SEs, average marginal effects and likelihood-ratio tests of the
# travel blocks, plus the S1-S3 and S5 sensitivities, Table 2 (2021 travel
# by presence in the 2023 data, on Model A's sample) and the Table 6 material
# (results against the predictions). Every table goes to one workbook in
# dist/logit_results.
#
# Run after index.R has loaded `database` (real estimation needs the user's
# authorization):
#   source("modules/logit/logit.R")
# Set `logit_output_path` before sourcing to write somewhere else.

if (!exists("logit_output_path")) {
  logit_output_path <- file.path(
    "dist",
    "logit_results",
    paste0(format(Sys.time(), "%Y-%m-%d_%H-%M-%S"), "_logit_results.xlsx")
  )
}

logit_specs <- CONFIG$LOGIT_SPECS
logit_channel <- logit_specs$variables$channel
logit_travel_groups <- logit_specs$variables$travel

# A zero-filled predictor is followed by its missing dummy.
logit_controls <- logit_specs$variables$controls
for (variable in intersect(names(logit_specs$zero_fill), logit_controls)) {
  logit_controls <- append(
    logit_controls,
    unname(logit_specs$zero_fill[[variable]]),
    after = match(variable, logit_controls)
  )
}

logit_specification <- data.frame(
  variable = c(
    logit_channel,
    logit_controls,
    unlist(logit_travel_groups, use.names = FALSE)
  ),
  block = c(
    "channel (M0)",
    rep("controls (M1)", length(logit_controls)),
    paste0(
      "travel ",
      rep(names(logit_travel_groups), lengths(logit_travel_groups)),
      " (M2)"
    )
  )
)

logit_fits <- fit_logit_models(
  database,
  logit_controls,
  logit_travel_groups,
  logit_specs$models
)
logit_sensitivities <- fit_logit_sensitivities(
  database,
  logit_controls,
  logit_travel_groups
)

logit_result <- list(
  specification = logit_specification,
  models = logit_fits,
  sensitivities = logit_sensitivities,
  sample_flow = get_logit_sample_flow(database, logit_fits),
  missing_rule = logit_fits[[1]]$missing_rule,
  travel_comparison = get_travel_comparison_table(
    database,
    logit_fits$A$used_rows,
    logit_travel_groups
  )
)
# Table 6 material: the M2 results against the pre-specified predictions.
logit_result$predictions <- get_prediction_comparison_table(logit_result)

write_logit_results(logit_result, logit_output_path)
message("Logit results written: ", logit_output_path)
