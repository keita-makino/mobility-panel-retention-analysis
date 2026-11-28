# Formatted Table 6 (instructions §5.2): one row per predicted group with the
# prediction, a factual summary of the B1 and B2 results from
# get_prediction_comparison_table() and an empty verdict cell to fill in by
# hand. No verdict is written here.

# "p = 0.040", or "p < 0.001".
format_p_value <- function(p) {
  if (p < 0.001) {
    return("p < 0.001")
  }
  paste("p =", formatC(signif(p, 2), digits = 2, format = "fg", flag = "#"))
}

# One-line result of a group in a model.
get_prediction_result_text <- function(row) {
  sprintf(
    paste(
      "LR chi2 = %.2f (df %d), %s. Predicted sign in %d of %d levels; 95%% CI excludes 0",
      "in %d (%d with the predicted sign). Levels in the predicted order in %d of %d measures."
    ),
    row$lr_statistic, as.integer(row$lr_df), format_p_value(row$lr_p_value),
    row$as_predicted, row$levels, row$excludes_zero, row$excludes_zero_as_predicted,
    row$measures_ordered, row$measures
  )
}

write_prediction_table <- function(
  wb,
  sheet,
  comparison,
  title = "Table 6. RQ1c: predictions vs results (M2 of Models B1 and B2)"
) {
  summary <- comparison$summary
  groups <- unique(summary$group)
  result_models <- c(B1 = "B1 (consent) result", B2 = "B2 (return) result")
  header <- c("", "Prediction", unname(result_models), "Verdict: consistent / not consistent / unclear")

  openxlsx::addWorksheet(wb, sheet)
  openxlsx::writeData(wb, sheet, title, startCol = 1, startRow = 1)
  openxlsx::addStyle(wb, sheet, openxlsx::createStyle(textDecoration = "bold"), rows = 1, cols = 1)
  openxlsx::writeData(wb, sheet, t(header), startCol = 1, startRow = 3, colNames = FALSE)
  rows <- 3L + seq_along(groups)
  for (i in seq_along(groups)) {
    row <- summary[summary$group == groups[i], ][1, ]
    prediction <- paste0(
      if (row$predicted_sign < 0) "Negative" else "Positive",
      "; stronger in ", row$stronger_in
    )
    openxlsx::writeData(wb, sheet, paste("Group", groups[i]), startCol = 1, startRow = rows[i])
    openxlsx::writeData(wb, sheet, prediction, startCol = 2, startRow = rows[i])
    for (j in seq_along(result_models)) {
      d <- summary[summary$group == groups[i] & summary$model == names(result_models)[j], ]
      text <- if (nrow(d)) get_prediction_result_text(d) else "Not estimated."
      openxlsx::writeData(wb, sheet, text, startCol = 2L + j, startRow = rows[i])
    }
  }

  notes <- c(
    paste(
      "Results: M2 of each model. LR: the group removed from M2, given the other two groups (Table 5).",
      "Levels: every level of the group's measures against its base, from the M2 average marginal",
      "effects (Tables 3 and 4); missing and \"not available\" levels have no prediction. Levels in the",
      "predicted order: the point estimates run from the base (0) through the levels in the predicted",
      "direction. Level by level in the Table 6 detail sheet."
    ),
    paste(
      "B1 is estimated on convenience and mail-online only and B2 on the consenters of all three",
      "channels, so \"stronger in B1 / B2\" compares different samples and outcomes."
    ),
    "Verdict: to be filled in by hand, in \"consistent with\" language."
  )
  note_rows <- max(rows) + 1L + seq_along(notes)
  for (i in seq_along(notes)) {
    openxlsx::writeData(wb, sheet, notes[i], startCol = 1, startRow = note_rows[i])
  }

  wrap <- openxlsx::createStyle(wrapText = TRUE, valign = "top")
  openxlsx::addStyle(wb, sheet, wrap, rows = rows, cols = 1:5, gridExpand = TRUE)
  openxlsx::addStyle(wb, sheet,
    openxlsx::createStyle(fgFill = "#FFF2CC", border = "TopBottomLeftRight", borderColour = "#BFBFBF"),
    rows = rows, cols = 5, gridExpand = TRUE, stack = TRUE
  )
  openxlsx::addStyle(wb, sheet,
    openxlsx::createStyle(textDecoration = "bold", border = "bottom", wrapText = TRUE, valign = "bottom"),
    rows = 3, cols = 1:5, gridExpand = TRUE
  )
  openxlsx::addStyle(wb, sheet, openxlsx::createStyle(textDecoration = "bold"),
    rows = rows, cols = 1, gridExpand = TRUE, stack = TRUE
  )
  openxlsx::addStyle(wb, sheet, openxlsx::createStyle(fontColour = "#595959", fontSize = 9),
    rows = note_rows, cols = 1, gridExpand = TRUE
  )
  openxlsx::setColWidths(wb, sheet, cols = 1:5, widths = c(10, 22, 48, 48, 30))
  openxlsx::setRowHeights(wb, sheet, rows = rows, heights = 90)
  invisible(list(rows = setNames(rows, groups), result_cols = c(B1 = 3L, B2 = 4L), verdict_col = 5L))
}
