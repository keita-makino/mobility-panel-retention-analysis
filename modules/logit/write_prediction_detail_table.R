# Formatted detail for Table 6, from get_prediction_comparison_table(): one
# row per level of each measure of a predicted group, with the predicted
# sign and, for every model, the M2 average marginal effect, its 95%
# interval, whether it has the predicted sign, whether the interval excludes
# 0 and (on the measure's first row) whether the levels run in the predicted
# order; last, which of B1 and B2 has the larger absolute effect. Facts
# only; no verdict.
write_prediction_detail_table <- function(
  wb,
  sheet,
  comparison,
  title = "Table 6 detail: M2 average marginal effects (pp) against the predicted signs"
) {
  detail <- comparison$detail
  models <- unique(detail$model)
  kinds <- c("ame", "conf_low", "conf_high", "as_predicted", "excludes_zero", "ordered_as_predicted")
  kind_titles <- c("AME", "95% low", "95% high", "As predicted", "CI excl. 0", "In order")
  yes_no <- function(x) if (is.na(x)) "" else if (x) "yes" else "no"

  # Columns: measure, level, predicted sign, then six per model, with an
  # empty column before each model and before the B1-B2 comparison.
  model_cols <- lapply(seq_along(models), function(i) 3L + (i - 1L) * 7L + 1L + seq_along(kinds))
  names(model_cols) <- models
  compare <- all(c("B1", "B2") %in% models)
  larger_col <- max(unlist(model_cols)) + 2L
  last_col <- if (compare) larger_col else max(unlist(model_cols))

  label_of <- function(variable) {
    definition <- get_variable_definitions_by_names(variable)
    if (length(definition)) definition[[1]]$label else variable
  }
  cells <- list()
  add <- function(row, col, value, format = NULL) {
    cells[[length(cells) + 1L]] <<- list(row = row, col = col, value = value, format = format)
  }
  predictions <- CONFIG$LOGIT_SPECS$predictions
  block_rows <- integer()
  rows <- data.frame(row = integer(), variable = character(), level = character())
  r <- 3L
  for (group in unique(detail$group)) {
    r <- r + 1L
    block_rows <- c(block_rows, r)
    add(r, 1L, paste0(
      "Group ", group, ": ",
      if (predictions[[group]]$sign < 0) "negative" else "positive",
      "; stronger in ", predictions[[group]]$stronger_in
    ))
    for (variable in unique(detail$variable[detail$group == group])) {
      d <- detail[detail$variable == variable, ]
      levels_shown <- unique(d$level)
      for (i in seq_along(levels_shown)) {
        r <- r + 1L
        rows <- rbind(rows, data.frame(row = r, variable = variable, level = levels_shown[i]))
        here <- d[d$level == levels_shown[i], ]
        if (i == 1L) {
          add(r, 1L, paste0(label_of(variable), " (base: ", format_level_label(here$base[1]), ")"))
        }
        add(r, 2L, format_level_label(levels_shown[i]))
        predicted <- here$predicted_sign[1]
        add(r, 3L, if (is.na(predicted)) "none" else if (predicted < 0) "\u2212" else "+")
        for (model in models) {
          m <- here[here$model == model, ]
          if (!nrow(m)) next
          cols <- model_cols[[model]]
          for (j in 1:3) add(r, cols[j], round(m[[kinds[j]]], 2), "0.00")
          # A level without a prediction leaves "As predicted" empty.
          if (!is.na(m$as_predicted)) add(r, cols[4], yes_no(m$as_predicted))
          add(r, cols[5], yes_no(m$excludes_zero))
          if (i == 1L) add(r, cols[6], yes_no(m$ordered_as_predicted))
        }
        if (compare && !is.na(predicted)) {
          b1 <- abs(here$ame[here$model == "B1"])
          b2 <- abs(here$ame[here$model == "B2"])
          if (length(b1) && length(b2)) {
            add(r, larger_col, if (b1 > b2) "B1" else if (b2 > b1) "B2" else "equal")
          }
        }
      }
    }
  }

  notes <- c(
    paste(
      "AME: M2 average marginal effect in percentage points with its robust 95% interval, to 2 decimals",
      "(as in Tables 3 and 4). Predicted sign from the instructions (\u00a74.3) for every level against the",
      "base; missing and \"not available\" levels have none."
    ),
    paste(
      "As predicted: the AME has the predicted sign. CI excl. 0: the interval excludes 0, in either",
      "direction. In order (first row of a measure): the point estimates run from the base (0) through",
      "the levels with a prediction in the predicted direction."
    ),
    if (compare) {
      paste(
        "Larger |AME|: B1 or B2, by the absolute AME of the level. B1 is estimated on convenience and",
        "mail-online only and B2 on the consenters of all three channels, so the two differ in sample",
        "and outcome."
      )
    },
    "Unrounded values are in the Predictions vs results sheet."
  )
  note_rows <- r + 1L + seq_along(notes)
  for (i in seq_along(notes)) add(note_rows[i], 1L, notes[i])

  # Write.
  openxlsx::addWorksheet(wb, sheet)
  value_cols <- c(3L, unlist(model_cols), if (compare) larger_col)
  value_style <- function(format = "GENERAL") {
    openxlsx::createStyle(fontName = "Consolas", fontSize = 10, halign = "right", numFmt = format)
  }
  openxlsx::addStyle(wb, sheet, value_style(), rows = rows$row, cols = value_cols, gridExpand = TRUE)
  for (cell in cells) {
    openxlsx::writeData(wb, sheet, cell$value, startCol = cell$col, startRow = cell$row)
    if (!is.null(cell$format)) {
      openxlsx::addStyle(wb, sheet, value_style(cell$format), rows = cell$row, cols = cell$col)
    }
  }
  openxlsx::writeData(wb, sheet, title, startCol = 1, startRow = 1)
  openxlsx::addStyle(wb, sheet, openxlsx::createStyle(textDecoration = "bold"), rows = 1, cols = 1)
  openxlsx::writeData(wb, sheet, t(c("Measure", "Level", "Predicted")), startCol = 1, startRow = 3, colNames = FALSE)
  for (model in models) {
    cols <- model_cols[[model]]
    openxlsx::writeData(wb, sheet, LOGIT_TABLE_MODEL_TITLES[[model]], startCol = cols[1], startRow = 2)
    openxlsx::mergeCells(wb, sheet, cols = cols, rows = 2)
    openxlsx::addStyle(wb, sheet,
      openxlsx::createStyle(textDecoration = "bold", halign = "center", fgFill = LOGIT_TABLE_MODEL_FILLS[[model]]),
      rows = 2, cols = cols, gridExpand = TRUE
    )
    openxlsx::writeData(wb, sheet, t(kind_titles), startCol = cols[1], startRow = 3, colNames = FALSE)
  }
  if (compare) {
    openxlsx::writeData(wb, sheet, "B1 vs B2", startCol = larger_col, startRow = 2)
    openxlsx::writeData(wb, sheet, "Larger |AME|", startCol = larger_col, startRow = 3)
    openxlsx::addStyle(wb, sheet, openxlsx::createStyle(textDecoration = "bold", halign = "center"),
      rows = 2, cols = larger_col
    )
  }
  header <- openxlsx::createStyle(textDecoration = "bold", halign = "center", border = "bottom")
  openxlsx::addStyle(wb, sheet, header, rows = 3, cols = seq_len(last_col), gridExpand = TRUE)
  openxlsx::addStyle(wb, sheet, openxlsx::createStyle(textDecoration = "bold", border = "bottom"),
    rows = 3, cols = 1:2, gridExpand = TRUE
  )
  heading <- openxlsx::createStyle(textDecoration = "bold", fgFill = "#F2F2F2")
  openxlsx::addStyle(wb, sheet, heading, rows = block_rows, cols = seq_len(last_col), gridExpand = TRUE, stack = TRUE)
  openxlsx::addStyle(wb, sheet, openxlsx::createStyle(fontColour = "#595959", fontSize = 9),
    rows = note_rows, cols = 1, gridExpand = TRUE
  )
  openxlsx::setColWidths(wb, sheet, cols = 1:3, widths = c(40, 22, 10))
  openxlsx::setColWidths(wb, sheet, cols = unlist(model_cols), widths = 9)
  spacers <- setdiff(4:last_col, value_cols)
  if (length(spacers)) openxlsx::setColWidths(wb, sheet, cols = spacers, widths = 2)
  if (compare) openxlsx::setColWidths(wb, sheet, cols = larger_col, widths = 12)
  openxlsx::freezePane(wb, sheet, firstActiveRow = 4, firstActiveCol = 4)
  invisible(list(rows = rows, model_cols = model_cols, larger_col = if (compare) larger_col))
}
