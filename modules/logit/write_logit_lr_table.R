# Formatted Table 5: the likelihood-ratio tests of the travel block (M2 vs
# M1) and of each travel group given the other two (M2 vs M2 without the
# group), with chi2, df and p for each model. Same look as the coefficient
# table. Built from the logit result object only; no data are read.
write_logit_lr_table <- function(
  wb,
  sheet,
  result,
  title = "Table 5. Likelihood-ratio tests of the travel block and of each travel group"
) {
  fits <- result$models
  models <- names(fits)
  comparisons <- c(
    `All travel` = "All travel",
    V = "Travel V given S and O",
    S = "Travel S given V and O",
    O = "Travel O given V and S"
  )
  restricted <- c(
    `All travel` = "M1 (M2 without travel)",
    V = "M2 without V",
    S = "M2 without S",
    O = "M2 without O"
  )

  # Columns: test, restricted model, then chi2, df and p per model, with an
  # empty column between models.
  model_cols <- lapply(seq_along(models), function(i) 2L + (i - 1L) * 4L + 1:3)
  names(model_cols) <- models
  value_cols <- unlist(model_cols)
  last_col <- max(value_cols)

  cells <- list()
  add <- function(row, col, value, format = NULL) {
    cells[[length(cells) + 1L]] <<- list(row = row, col = col, value = value, format = format)
  }
  size_row <- 4L
  add(size_row, 1L, "Individuals (n)")
  for (model in models) {
    fit <- fits[[model]]$fit
    add(size_row, model_cols[[model]][1], fit$n[match("M2", fit$specification)], "0")
  }
  test_rows <- size_row + seq_along(comparisons)
  for (i in seq_along(comparisons)) {
    r <- test_rows[i]
    add(r, 1L, comparisons[[i]])
    add(r, 2L, restricted[[i]])
    for (model in models) {
      tests <- fits[[model]]$likelihood_ratio_tests
      k <- match(names(comparisons)[i], tests$comparison)
      if (is.na(k)) next
      cols <- model_cols[[model]]
      add(r, cols[1], round(tests$statistic[k], 2), "0.00")
      add(r, cols[2], as.integer(tests$df[k]), "0")
      if (tests$p_value[k] < 0.001) {
        add(r, cols[3], "<0.001")
      } else {
        p <- get_significant_cell(tests$p_value[k], 2)
        add(r, cols[3], p$value, p$format)
      }
    }
  }

  problems <- unlist(lapply(models, function(model) {
    tests <- fits[[model]]$likelihood_ratio_tests
    flagged <- tests$reduced_fit_problems != "none"
    if (any(flagged)) paste0(model, " ", tests$comparison[flagged], ": ", tests$reduced_fit_problems[flagged])
  }))
  notes <- c(
    paste(
      "chi2 = 2 (LL of M2 - LL of the restricted model), with df = the number of parameters removed;",
      "p to 2 significant figures. Each group is tested given the other two. Grey: p >= 0.1."
    ),
    if ("B1" %in% models) "B1: convenience and mail-online only (see Table 4).",
    if (length(problems)) {
      paste0("Restricted-model fit problems: ", paste(problems, collapse = "; "), ".")
    } else {
      "No restricted model had fit problems (LR tests (M2) sheet, reduced_fit_problems)."
    }
  )
  note_rows <- max(test_rows) + 1L + seq_along(notes)
  for (i in seq_along(notes)) add(note_rows[i], 1L, notes[i])

  # Write.
  openxlsx::addWorksheet(wb, sheet)
  value_style <- function(format = "GENERAL") {
    openxlsx::createStyle(fontName = "Consolas", fontSize = 10, halign = "right", numFmt = format)
  }
  openxlsx::addStyle(
    wb, sheet, value_style(),
    rows = c(size_row, test_rows), cols = value_cols, gridExpand = TRUE
  )
  for (cell in cells) {
    openxlsx::writeData(wb, sheet, cell$value, startCol = cell$col, startRow = cell$row)
    if (!is.null(cell$format)) {
      openxlsx::addStyle(wb, sheet, value_style(cell$format), rows = cell$row, cols = cell$col)
    }
  }
  openxlsx::writeData(wb, sheet, title, startCol = 1, startRow = 1)
  openxlsx::addStyle(wb, sheet, openxlsx::createStyle(textDecoration = "bold"), rows = 1, cols = 1)
  openxlsx::writeData(wb, sheet, t(c("Test", "Restricted model")), startCol = 1, startRow = 3, colNames = FALSE)
  for (model in models) {
    cols <- model_cols[[model]]
    openxlsx::writeData(wb, sheet, LOGIT_TABLE_MODEL_TITLES[[model]], startCol = cols[1], startRow = 2)
    openxlsx::mergeCells(wb, sheet, cols = cols, rows = 2)
    openxlsx::addStyle(
      wb, sheet,
      openxlsx::createStyle(textDecoration = "bold", halign = "center", fgFill = LOGIT_TABLE_MODEL_FILLS[[model]]),
      rows = 2, cols = cols, gridExpand = TRUE
    )
    openxlsx::writeData(wb, sheet, t(c("chi2", "df", "p")), startCol = cols[1], startRow = 3, colNames = FALSE)
  }
  header <- openxlsx::createStyle(textDecoration = "bold", halign = "center", border = "bottom")
  openxlsx::addStyle(wb, sheet, header, rows = 3, cols = seq_len(last_col), gridExpand = TRUE)
  openxlsx::addStyle(wb, sheet, openxlsx::createStyle(textDecoration = "bold", border = "bottom"),
    rows = 3, cols = 1:2, gridExpand = TRUE
  )
  openxlsx::addStyle(wb, sheet, openxlsx::createStyle(fontColour = "#595959", fontSize = 9),
    rows = note_rows, cols = 1, gridExpand = TRUE
  )

  # Grey when the p-value is a number of 0.1 or more ("<0.001" is text).
  grey <- openxlsx::createStyle(fontColour = "#BFBFBF")
  for (model in models) {
    cols <- model_cols[[model]]
    p_ref <- paste0("$", openxlsx::int2col(cols[3]), min(test_rows))
    openxlsx::conditionalFormatting(wb, sheet,
      cols = cols, rows = test_rows,
      type = "expression", rule = paste0("AND(ISNUMBER(", p_ref, "),", p_ref, ">=0.1)"),
      style = grey
    )
  }

  openxlsx::setColWidths(wb, sheet, cols = 1:2, widths = c(26, 24))
  openxlsx::setColWidths(wb, sheet, cols = value_cols, widths = 9)
  openxlsx::setColWidths(wb, sheet, cols = setdiff(3:last_col, value_cols), widths = 2)
  openxlsx::freezePane(wb, sheet, firstActiveRow = 4, firstActiveCol = 3)
  invisible(list(test_rows = test_rows, size_row = size_row, model_cols = model_cols))
}
