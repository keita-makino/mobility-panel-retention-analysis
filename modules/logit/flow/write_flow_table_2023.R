# Writes the flow table (create_flow_table_2023()), the ICLV reconciliation
# (reconcile_iclv_sample()) and the ICLV missing-value summary
# (get_iclv_missing_summary()) to one workbook. Cells that do not apply are
# written as a dash.
write_flow_table_2023 <- function(result, output_path) {
  dir.create(dirname(output_path), recursive = TRUE, showWarnings = FALSE)
  wb <- createWorkbook()
  bold <- createStyle(textDecoration = "bold")
  wrap <- createStyle(wrapText = TRUE, valign = "top")

  add_sheet <- function(name, blocks, widths = NULL) {
    addWorksheet(wb, name)
    row <- 1
    for (title in names(blocks)) {
      block <- blocks[[title]]
      if (nzchar(title)) {
        writeData(wb, name, title, startRow = row)
        addStyle(wb, name, bold, rows = row, cols = 1)
        row <- row + 1
      }
      if (is.character(block)) {
        writeData(wb, name, block, startRow = row)
        row <- row + length(block) + 1
      } else {
        writeData(wb, name, block, startRow = row, keepNA = TRUE, na.string = "-", headerStyle = bold)
        row <- row + nrow(block) + 2
      }
    }
    if (!is.null(widths)) setColWidths(wb, name, cols = seq_along(widths), widths = widths)
  }

  table <- result$flow$table %>% select(-notes)
  add_sheet(
    "Flow table",
    list(
      "Table 3.1 (replacement): from 2021 respondents to the estimation samples" = table,
      "Table notes" = result$table_notes
    ),
    widths = c(8, 70, rep(12, 7))
  )
  add_sheet(
    "Row notes",
    list("What each row counts" = result$flow$table %>% select(row, label, notes)),
    widths = c(8, 60, 120)
  )
  addStyle(wb, "Row notes", wrap, rows = seq_len(nrow(result$flow$table)) + 2, cols = 3, gridExpand = TRUE)
  add_sheet(
    "L-Non-OP",
    list("L-Non-OP by original recruitment (paper = 2018 mail-online and mail-mail panelists)" = result$flow$l_non_op),
    widths = c(8, 70, 12, 12, 12)
  )
  add_sheet(
    "Detail (Table 1 rows)",
    list(
      "The Table 1 rows for every column; longitudinal records with an unknown source are in their own column" =
        result$flow$detail
    ),
    widths = c(18, rep(14, 7))
  )
  add_sheet(
    "ICLV reconciliation",
    list(
      "Counts (chapter build of 2026-11-24/26 vs the flow table)" = result$reconciliation$totals,
      "Records lost or gained, by reason (first reason that applies)" = result$reconciliation$reasons
    ),
    widths = c(48, 12, 62, rep(12, 7))
  )
  add_sheet(
    "Outcome definitions",
    list("Row 9 against the outcome of the current ICLV build, among the consented (row 7)" = result$reconciliation$outcomes),
    widths = c(80, rep(12, 6))
  )
  add_sheet(
    "ICLV missing",
    list("ICLV model variables missing among the consented with ICLV values (row 7 minus row 11c)" = result$iclv_missing),
    widths = c(36, 22, rep(12, 6))
  )
  add_sheet(
    "Checks",
    list(
      "Column arithmetic of the flow table (0 = holds)" = result$flow$checks,
      "First-timer columns minus the committee's Table 1 (0 = equal)" = result$flow$table1_comparison,
      "First-timer columns minus the delivered Table 1 RDS of 2026-11-30 (0 = equal)" = result$deliverable_comparison
    ),
    widths = c(36, rep(12, 7))
  )

  saveWorkbook(wb, output_path, overwrite = TRUE)
  invisible(output_path)
}
