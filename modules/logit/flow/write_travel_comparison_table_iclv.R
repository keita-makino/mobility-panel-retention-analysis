# Formatted Table 2b from get_travel_comparison_table_iclv(): for each column
# (the ICLV's channel categories, TRAVEL_ICLV_COLUMNS), the column percentages
# of those in and not in the 2023 data, one row per level in blocks V, S and
# O, with the column sizes on top. Same look as Table 2
# (write_travel_comparison_table()). Built from the table only; no data are
# read.
write_travel_comparison_table_iclv <- function(wb, sheet, table) {
  columns <- names(TRAVEL_ICLV_COLUMNS)
  column_titles <- setNames(
    c("F-OP", "F-NO", "(First-time subtotal)", "L-OP", "L-NO", "(Total)"),
    columns
  )
  outcome_titles <- c("In 2023", "Not in 2023")

  # Columns: variable, level, then In / Not in 2023 per column, with an
  # empty column between them.
  channel_cols <- lapply(seq_along(columns), function(i) 2L + (i - 1L) * 3L + 1:2)
  names(channel_cols) <- columns
  col_of <- function(column, returned) channel_cols[[column]][if (returned) 1L else 2L]
  value_cols <- unlist(channel_cols)
  last_col <- max(value_cols)

  cells <- list()
  add <- function(row, col, value) {
    cells[[length(cells) + 1L]] <<- list(row = row, col = col, value = value)
  }

  # Column sizes.
  size_row <- 4L
  add(size_row, 1L, "Respondents (n)")
  for (column in columns) {
    for (returned in c(TRUE, FALSE)) {
      k <- which(table$channel == column & table$in_2023 == returned)[1]
      add(size_row, col_of(column, returned), table$column_n[k])
    }
  }

  # Body: a block heading before each travel group, then one row per level.
  label_of <- function(variable) {
    definition <- get_variable_definitions_by_names(variable)
    if (length(definition)) definition[[1]]$label else variable
  }
  block_rows <- integer()
  rows <- data.frame(row = integer(), variable = character(), level = character())
  r <- size_row
  for (group in unique(table$group)) {
    r <- r + 1L
    block_rows <- c(block_rows, r)
    add(r, 1L, paste("Travel", group))
    for (variable in unique(table$variable[table$group == group])) {
      levels_shown <- unique(table$level[table$variable == variable])
      for (i in seq_along(levels_shown)) {
        r <- r + 1L
        rows <- rbind(rows, data.frame(row = r, variable = variable, level = levels_shown[i]))
        add(r, 1L, if (i == 1L) label_of(variable) else "")
        add(r, 2L, format_level_label(levels_shown[i]))
        for (column in columns) {
          for (returned in c(TRUE, FALSE)) {
            k <- which(
              table$variable == variable & table$level == levels_shown[i] &
                table$channel == column & table$in_2023 == returned
            )
            add(r, col_of(column, returned), round(table$percent[k], 1))
          }
        }
      }
    }
  }

  # Every variable has the same column sizes.
  all_n <- sum(unique(table[table$channel == "Total", c("in_2023", "column_n")])$column_n)
  r <- r + 2L
  notes <- c(
    paste0(
      "Column percentages (each column of a variable sums to 100) of the ICLV estimation sample ",
      "(n = ", format(all_n, big.mark = ","), "; Table 1 rows (with L), row E4). In 2023 = the ICLV outcome: ",
      "consented and retained in the 2023 wave (row E4a)."
    ),
    paste(
      "Columns: the ICLV's channel categories. F = first-time respondents (F-OP: opinion panel; F-NO:",
      "convenience and mail-online); L = longitudinal respondents by original recruitment (L-OP: opinion",
      "panel; L-NO: 2018 paper and convenience)."
    ),
    paste(
      "Rows: the travel measures of Table 2a with the logit codings (tertile cut points from eligible",
      "first-timers). The sample follows the ICLV's rules, not the logits': consenters only, dropped when an",
      "ICLV model variable is missing. So a \"Missing\" level can appear for any measure, and the first-time",
      "columns differ from Table 2a."
    ),
    paste(
      "Commute frequency, commute distance and working or studying at home: \"Not working or studying\"",
      "holds those not known to work or study (neither, or status missing)."
    ),
    "A level without a case in the sample is not shown. Counts are in the Travel by return (ICLV) sheet."
  )
  note_rows <- r + seq_along(notes) - 1L
  for (i in seq_along(notes)) add(note_rows[i], 1L, notes[i])

  # Write.
  openxlsx::addWorksheet(wb, sheet)
  for (cell in cells) {
    openxlsx::writeData(wb, sheet, cell$value, startCol = cell$col, startRow = cell$row)
  }
  openxlsx::writeData(
    wb, sheet,
    "2021 travel by presence in the 2023 data, ICLV estimation sample (column percentages)",
    startCol = 1, startRow = 1
  )
  openxlsx::addStyle(wb, sheet, openxlsx::createStyle(textDecoration = "bold"), rows = 1, cols = 1)
  openxlsx::writeData(wb, sheet, t(c("Variable", "Level")), startCol = 1, startRow = 3, colNames = FALSE)
  for (column in columns) {
    cols <- channel_cols[[column]]
    openxlsx::writeData(wb, sheet, column_titles[[column]], startCol = cols[1], startRow = 2)
    openxlsx::mergeCells(wb, sheet, cols = cols, rows = 2)
    openxlsx::writeData(wb, sheet, t(outcome_titles), startCol = cols[1], startRow = 3, colNames = FALSE)
  }
  number_style <- function(format) {
    openxlsx::createStyle(fontName = "Consolas", fontSize = 10, halign = "right", numFmt = format)
  }
  openxlsx::addStyle(wb, sheet, number_style("0"), rows = size_row, cols = value_cols, gridExpand = TRUE)
  openxlsx::addStyle(wb, sheet, number_style("0.0"), rows = rows$row, cols = value_cols, gridExpand = TRUE)
  openxlsx::addStyle(wb, sheet, openxlsx::createStyle(textDecoration = "bold", halign = "center"),
    rows = 2, cols = seq_len(last_col), gridExpand = TRUE
  )
  header <- openxlsx::createStyle(textDecoration = "bold", halign = "center", border = "bottom")
  openxlsx::addStyle(wb, sheet, header, rows = 3, cols = seq_len(last_col), gridExpand = TRUE)
  openxlsx::addStyle(wb, sheet, openxlsx::createStyle(textDecoration = "bold", border = "bottom"),
    rows = 3, cols = 1:2, gridExpand = TRUE
  )
  heading <- openxlsx::createStyle(textDecoration = "bold", fgFill = "#F2F2F2")
  openxlsx::addStyle(wb, sheet, heading,
    rows = block_rows, cols = seq_len(last_col), gridExpand = TRUE, stack = TRUE
  )
  openxlsx::addStyle(wb, sheet, openxlsx::createStyle(fontColour = "#595959", fontSize = 9),
    rows = note_rows, cols = 1, gridExpand = TRUE
  )
  openxlsx::setColWidths(wb, sheet, cols = 1:2, widths = c(34, 26))
  openxlsx::setColWidths(wb, sheet, cols = value_cols, widths = 11)
  openxlsx::setColWidths(wb, sheet, cols = setdiff(3:last_col, value_cols), widths = 2)
  openxlsx::freezePane(wb, sheet, firstActiveRow = 4, firstActiveCol = 3)
  invisible(list(rows = rows, size_row = size_row, channel_cols = channel_cols))
}
