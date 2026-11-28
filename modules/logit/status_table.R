# Table 1: the status table (the disposition flow of first-time respondents
# by channel), written into a copy of the committee's 2026-11-25 template.
# The copy needs two rows labelled A3c and A3d in column A, inserted by hand
# below A3b; write_status_table_2023() fills in everything else. The result
# object is saved next to the workbook.
#
# Run after index.R has loaded `database` (the table holds aggregates, so it
# needs the user's permission):
#   source("modules/logit/status_table.R")
# Set `status_table_template_path` or `status_table_output_path` before
# sourcing to use other files.

if (!exists("status_table_template_path")) {
  status_table_template_path <- file.path(
    ".reference",
    "Ch3_status_table_template_2026-11-28.xlsx"
  )
}
if (!exists("status_table_output_path")) {
  status_table_output_path <- file.path(
    "dist",
    "status_table",
    paste0(format(Sys.time(), "%Y-%m-%d_%H-%M-%S"), "_status_table.xlsx")
  )
}

status_table <- create_status_table_2023(database)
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
