# Writes the disposition flow table in the chapter's rows
# (get_disposition_flow_table()), the Table 1 rows with the longitudinal
# columns it is built from (create_status_table_longitudinal()), Table 2a
# (Table 2 of the logit workbook, Model A's sample, unchanged) and Table 2b
# (get_travel_comparison_table_iclv()) to one workbook, with plain sheets of
# the counts and the checks. Cells that do not apply are written as a dash.
write_longitudinal_tables <- function(result, output_path) {
  dir.create(dirname(output_path), recursive = TRUE, showWarnings = FALSE)
  wb <- openxlsx::createWorkbook()
  bold <- openxlsx::createStyle(textDecoration = "bold")
  wrap <- openxlsx::createStyle(wrapText = TRUE, valign = "top")
  headers <- c(
    OP = "F-OP",
    Convenience = "F-CV",
    `Mail-online` = "F-MO",
    `First-time subtotal` = "(First-time subtotal)",
    `L-OP` = "L-OP",
    `L-Non-OP` = "L-NO",
    Total = "(Total)"
  )

  # Disposition flow table in the chapter's rows.
  sheet <- "Table 3.1 (disposition flow)"
  flow_table <- result$flow_table$table
  body <- flow_table %>% select(row, label, all_of(names(headers)))
  names(body) <- c("Row", "Status", unname(headers))
  openxlsx::addWorksheet(wb, sheet)
  openxlsx::writeData(wb, sheet, "Disposition flow of the dataset", startRow = 1)
  openxlsx::addStyle(wb, sheet, bold, rows = 1, cols = 1)
  openxlsx::writeData(wb, sheet, body, startRow = 3, keepNA = TRUE, na.string = "-", headerStyle = bold)
  body_rows <- 3L + seq_len(nrow(body))
  openxlsx::addStyle(
    wb, sheet, openxlsx::createStyle(numFmt = "#,##0", halign = "right"),
    rows = body_rows, cols = 2L + seq_along(headers), gridExpand = TRUE
  )
  note_start <- max(body_rows) + 2L
  openxlsx::writeData(wb, sheet, "Notes", startRow = note_start)
  openxlsx::addStyle(wb, sheet, bold, rows = note_start, cols = 1)
  openxlsx::writeData(wb, sheet, result$flow_table$table_notes, startRow = note_start + 1L)
  openxlsx::setColWidths(wb, sheet, cols = seq_len(2L + length(headers)), widths = c(6, 62, rep(12, length(headers))))
  openxlsx::freezePane(wb, sheet, firstActiveRow = 4, firstActiveCol = 3)

  sheet <- "Table 3.1 notes"
  openxlsx::addWorksheet(wb, sheet)
  row_notes <- flow_table %>%
    select(Row = row, Status = label, `Table 1 rows` = table1_rows, Notes = notes)
  openxlsx::writeData(wb, sheet, row_notes, headerStyle = bold)
  openxlsx::addStyle(wb, sheet, wrap, rows = 1L + seq_len(nrow(row_notes)), cols = c(2, 4), gridExpand = TRUE)
  openxlsx::setColWidths(wb, sheet, cols = 1:4, widths = c(6, 40, 18, 100))

  # The Table 1 rows with the longitudinal columns.
  sheet <- "Table 1 rows (with L)"
  table1 <- result$table1$table
  body <- table1 %>% select(row, label, all_of(names(headers)))
  names(body) <- c("Row", "Status", unname(headers))
  openxlsx::addWorksheet(wb, sheet)
  openxlsx::writeData(
    wb, sheet,
    "Table 1 with the longitudinal columns: disposition flow from 2021 to the estimation samples",
    startRow = 1
  )
  openxlsx::addStyle(wb, sheet, bold, rows = 1, cols = 1)
  openxlsx::writeData(wb, sheet, body, startRow = 3, keepNA = TRUE, na.string = "-", headerStyle = bold)
  body_rows <- 3L + seq_len(nrow(body))
  openxlsx::addStyle(
    wb, sheet, openxlsx::createStyle(numFmt = "#,##0", halign = "right"),
    rows = body_rows, cols = 2L + seq_along(headers), gridExpand = TRUE
  )
  note_start <- max(body_rows) + 2L
  openxlsx::writeData(wb, sheet, "Notes", startRow = note_start)
  openxlsx::addStyle(wb, sheet, bold, rows = note_start, cols = 1)
  openxlsx::writeData(wb, sheet, result$table1$table_notes, startRow = note_start + 1L)
  openxlsx::setColWidths(wb, sheet, cols = seq_len(2L + length(headers)), widths = c(6, 62, rep(12, length(headers))))
  openxlsx::freezePane(wb, sheet, firstActiveRow = 4, firstActiveCol = 3)

  sheet <- "Table 1 rows (with L) notes"
  openxlsx::addWorksheet(wb, sheet)
  row_notes <- table1 %>%
    select(Row = row, Status = label, `First-time (Table 1)` = notes_first_time, Longitudinal = notes_longitudinal)
  openxlsx::writeData(wb, sheet, row_notes, headerStyle = bold)
  openxlsx::addStyle(wb, sheet, wrap, rows = 1L + seq_len(nrow(row_notes)), cols = 2:4, gridExpand = TRUE)
  openxlsx::setColWidths(wb, sheet, cols = 1:4, widths = c(6, 40, 90, 70))

  # Table 2a (unchanged) and Table 2b.
  write_travel_comparison_table(wb, "Table 2a (logit sample)", result$table2a)
  write_travel_comparison_table_iclv(wb, "Table 2b (ICLV sample)", result$table2b)

  # Plain sheets.
  plain <- list(
    `Travel by return` = result$table2a,
    `Travel by return (ICLV)` = result$table2b
  )
  for (name in names(plain)) {
    openxlsx::addWorksheet(wb, name)
    openxlsx::writeData(wb, name, plain[[name]], headerStyle = bold)
  }

  sheet <- "Checks"
  openxlsx::addWorksheet(wb, sheet)
  blocks <- list(
    "Checks of this run (TRUE = holds)" = result$checks,
    "Table 3.1: row arithmetic for every column (0 = holds)" = result$flow_table$checks,
    "Table 1 with L: row identities for every column (0 = holds)" = result$table1$checks,
    "Table 1 with L: first-time columns minus Table 1 (0 = equal)" = result$table1$table1_comparison
  )
  row <- 1L
  for (title in names(blocks)) {
    openxlsx::writeData(wb, sheet, title, startRow = row)
    openxlsx::addStyle(wb, sheet, bold, rows = row, cols = 1)
    openxlsx::writeData(wb, sheet, blocks[[title]], startRow = row + 1L, headerStyle = bold)
    row <- row + nrow(blocks[[title]]) + 3L
  }
  openxlsx::setColWidths(wb, sheet, cols = 1:8, widths = c(70, rep(12, 7)))

  openxlsx::saveWorkbook(wb, output_path, overwrite = TRUE)
  invisible(output_path)
}
