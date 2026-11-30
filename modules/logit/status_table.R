# Table 1: the status table (the disposition flow of first-time respondents
# by channel, carried to the estimation samples), written into a copy of the
# committee's 2026-11-25 template. The copy needs rows labelled A3c-A3f
# below A3b, D and D1-D9 below C7a, and K5-K7 below K4, all in column A and
# inserted by hand; write_status_table_2023() fills in everything else. The
# result object is saved next to the workbook.
#
# Run after index.R has loaded `database` (the table holds aggregates, so it
# needs the user's permission):
#   source("modules/logit/status_table.R")
# Set `status_table_template_path` or `status_table_output_path` before
# sourcing to use other files.

if (!exists("status_table_template_path")) {
  status_table_template_path <- file.path(
    ".reference",
    "Ch3_status_table_template_2026-11-30.xlsx"
  )
}
if (!exists("status_table_output_path")) {
  status_table_output_path <- file.path(
    "dist",
    "status_table",
    paste0(format(Sys.time(), "%Y-%m-%d_%H-%M-%S"), "_status_table.xlsx")
  )
}

# The estimation samples of the M2 predictors, as in modules/logit/logit.R.
status_table_specs <- CONFIG$LOGIT_SPECS
status_table_controls <- status_table_specs$variables$controls
for (variable in intersect(names(status_table_specs$zero_fill), status_table_controls)) {
  status_table_controls <- append(
    status_table_controls,
    unname(status_table_specs$zero_fill[[variable]]),
    after = match(variable, status_table_controls)
  )
}
status_table_predictors <- c(
  status_table_specs$variables$channel,
  status_table_controls,
  unlist(status_table_specs$variables$travel, use.names = FALSE)
)
status_table_samples <- lapply(
  setNames(status_table_specs$models, status_table_specs$models),
  function(model) get_logit_estimation_sample(database, model, status_table_predictors)
)

status_table <- create_status_table_2023(database, status_table_samples)
status_table_replaced <- write_status_table_2023(
  status_table,
  status_table_template_path,
  status_table_output_path
)
saveRDS(status_table, sub("[.]xlsx$", ".rds", status_table_output_path))
if (length(status_table_replaced)) {
  message(
    "Template values replaced in rows: ",
    paste(names(status_table_replaced), collapse = ", ")
  )
}
message("Status table written: ", status_table_output_path)
