# Formatted coefficient sheet in the layout of the user's earlier ICLV summary
# workbook: variable, level, then the log-odds with stars for each model and
# specification. Conditional formatting colours the font (grey without a star,
# green or orange for a significant positive or negative value), so the colour
# follows a value that is edited by hand. Built from
# the result object of run_logit_models() only; no data are read.

LOGIT_TABLE_MODEL_TITLES <- c(
  A = "Model A: returned (all first-timers)",
  B1 = "Model B1: consented",
  B2 = "Model B2: returned (consenters)"
)
LOGIT_TABLE_MODEL_FILLS <- c(A = "#DDEBF7", B1 = "#E2EFDA", B2 = "#FCE4D6")

logit_stars <- function(p) {
  dplyr::case_when(p < 0.01 ~ "***", p < 0.05 ~ "**", p < 0.1 ~ "*", TRUE ~ "")
}

# "-0.481 ***", " 0.214 ** ": the sign and the stars take fixed widths, so the
# decimal points line up in a right-aligned monospace column.
logit_star_text <- function(estimate, p, digits = 3) {
  out <- sprintf(paste0("% .", digits, "f %-3s"), estimate, logit_stars(p))
  out[is.na(estimate)] <- NA_character_
  out
}

# "1_to_2_days" -> "1-2 days", "3_plus" -> "3+", "less_than_weekly" -> "Less than weekly".
logit_level_label <- function(x) {
  x <- gsub("_to_", "-", x, fixed = TRUE)
  x <- gsub("_plus", "+", x, fixed = TRUE)
  x <- gsub("_", " ", x, fixed = TRUE)
  paste0(toupper(substring(x, 1, 1)), substring(x, 2))
}

# Variable, level and base of each coefficient, read from the M2 marginal
# effect labels ("variable: level vs base"; a numeric predictor is its name).
logit_coefficient_terms <- function(fit) {
  ame <- fit$marginal_effects_pp$term
  is_factor <- grepl(": ", ame, fixed = TRUE)
  variable <- ifelse(is_factor, sub(":.*$", "", ame), ame)
  level <- ifelse(is_factor, sub("^[^:]+: (.+) vs .+$", "\\1", ame), NA_character_)
  base <- ifelse(is_factor, sub("^[^:]+: .+ vs (.+)$", "\\1", ame), NA_character_)
  data.frame(term = ifelse(is_factor, paste0(variable, level), variable), variable, level, base)
}

logit_coefficient_table_rows <- function(result) {
  fits <- result$models
  terms <- unique(do.call(rbind, lapply(fits, logit_coefficient_terms)))
  if (anyDuplicated(terms$term)) {
    stop("A coefficient name stands for different variables or levels.", call. = FALSE)
  }
  used <- unique(unlist(lapply(fits, function(fit) lapply(fit$coefficients, `[[`, "term"))))
  unlabelled <- setdiff(used, c("(Intercept)", terms$term))
  if (length(unlabelled)) {
    stop("Coefficients without a variable and level: ", paste(unlabelled, collapse = ", "), call. = FALSE)
  }
  terms <- terms[terms$term %in% used, , drop = FALSE]
  spec <- result$specification
  m2_order <- unique(unlist(lapply(fits, function(fit) fit$coefficients$M2$term)))
  terms <- terms[order(match(terms$variable, spec$variable), match(terms$term, m2_order)), , drop = FALSE]
  if (anyNA(match(terms$variable, spec$variable))) {
    stop("Coefficients for variables outside the specification.", call. = FALSE)
  }

  zero_fill <- CONFIG$LOGIT_SPECS$zero_fill
  label_of <- function(variable) {
    parent <- names(zero_fill)[zero_fill == variable]
    if (length(parent)) return(paste0(label_of(parent), ", missing dummy"))
    definition <- get_variable_definitions_by_names(variable)
    if (length(definition)) definition[[1]]$label else variable
  }
  dummy <- terms$level %in% "TRUE" & terms$base %in% "FALSE"
  first <- !duplicated(terms$variable)
  terms$variable_label <- ifelse(
    first,
    ifelse(is.na(terms$base) | dummy, vapply(terms$variable, label_of, character(1)),
           paste0(vapply(terms$variable, label_of, character(1)), " (base: ", logit_level_label(terms$base), ")")),
    ""
  )
  terms$level_label <- ifelse(is.na(terms$level) | dummy, "", logit_level_label(terms$level))
  block <- sub(" \\(M[0-9]\\)$", "", spec$block[match(terms$variable, spec$variable)])
  terms$block <- paste0(toupper(substring(block, 1, 1)), substring(block, 2))
  rbind(
    data.frame(term = "(Intercept)", variable = NA, level = NA, base = NA, variable_label = "Intercept",
               level_label = "", block = NA),
    terms
  )
}

write_logit_coefficient_table <- function(wb, sheet, result) {
  fits <- result$models
  models <- names(fits)
  specs <- c("M0", "M1", "M2")
  rows <- logit_coefficient_table_rows(result)

  # Columns: variable, level, then M0-M2 per model with an empty column between models.
  model_cols <- lapply(seq_along(models), function(i) 2L + (i - 1L) * 4L + seq_along(specs))
  names(model_cols) <- models
  last_col <- max(unlist(model_cols))

  # Body: a block heading before the first row of each block.
  block_rows <- integer()
  coefficient_rows <- integer()
  r <- 2L
  previous_block <- ""
  cells <- list()
  for (i in seq_len(nrow(rows))) {
    block <- rows$block[i]
    if (!is.na(block) && block != previous_block) {
      r <- r + 1L
      block_rows <- c(block_rows, r)
      cells[[length(cells) + 1L]] <- list(row = r, col = 1L, value = block)
      previous_block <- block
    }
    r <- r + 1L
    coefficient_rows <- c(coefficient_rows, r)
    cells[[length(cells) + 1L]] <- list(row = r, col = 1L, value = rows$variable_label[i])
    cells[[length(cells) + 1L]] <- list(row = r, col = 2L, value = rows$level_label[i])
    for (model in models) {
      for (j in seq_along(specs)) {
        coefficients <- fits[[model]]$coefficients[[specs[j]]]
        k <- match(rows$term[i], coefficients$term)
        if (!is.na(k)) {
          cells[[length(cells) + 1L]] <- list(
            row = r, col = model_cols[[model]][j],
            value = logit_star_text(coefficients$estimate[k], coefficients$p_value[k])
          )
        }
      }
    }
  }

  # Model fit and likelihood-ratio tests.
  r <- r + 2L
  fit_heading <- r
  cells[[length(cells) + 1L]] <- list(row = r, col = 1L, value = "Model fit")
  fit_rows <- c(N = "n", Returns = "events", `Log-likelihood` = "log_likelihood", `McFadden R2` = "mcfadden_r2")
  fit_formats <- c(n = "%.0f", events = "%.0f", log_likelihood = "%.3f", mcfadden_r2 = "%.3f")
  for (label in names(fit_rows)) {
    r <- r + 1L
    cells[[length(cells) + 1L]] <- list(row = r, col = 1L, value = label)
    for (model in models) {
      fit <- fits[[model]]$fit
      for (j in seq_along(specs)) {
        value <- fit[[fit_rows[[label]]]][match(specs[j], fit$specification)]
        cells[[length(cells) + 1L]] <- list(row = r, col = model_cols[[model]][j],
                                            value = sprintf(fit_formats[[fit_rows[[label]]]], value))
      }
    }
  }
  lr_labels <- c(`All travel` = "LR test, all travel (M2 vs M1)", V = "LR test, travel V removed from M2",
                 S = "LR test, travel S removed from M2", O = "LR test, travel O removed from M2")
  lr_rows <- integer()
  for (comparison in names(lr_labels)) {
    r <- r + 1L
    lr_rows <- c(lr_rows, r)
    cells[[length(cells) + 1L]] <- list(row = r, col = 1L, value = lr_labels[[comparison]])
    cells[[length(cells) + 1L]] <- list(row = r, col = 2L, value = "chi2 (df)")
    for (model in models) {
      tests <- fits[[model]]$likelihood_ratio_tests
      k <- match(comparison, tests$comparison)
      if (is.na(k)) next
      cells[[length(cells) + 1L]] <- list(
        row = r, col = model_cols[[model]][3],
        value = sprintf("%.2f (%d) %-3s", tests$statistic[k], as.integer(tests$df[k]), logit_stars(tests$p_value[k]))
      )
    }
  }
  r <- r + 2L
  notes <- c(
    "Log-odds of the outcome. *** p < 0.01, ** p < 0.05, * p < 0.1; green = significant positive, orange = significant negative, grey = p >= 0.1.",
    "Coefficient p-values use robust (HC0) standard errors; the LR tests use the likelihood-ratio p-value.",
    "M0: channel only; M1: + controls; M2: + travel groups V, S and O. Base category in parentheses.",
    "Income relative to rent: a missing income band is set to 0 with the missing dummy.",
    "Standard errors, confidence intervals and exact p-values are in the Coefficients sheet."
  )
  note_rows <- r + seq_along(notes) - 1L
  for (i in seq_along(notes)) cells[[length(cells) + 1L]] <- list(row = note_rows[i], col = 1L, value = notes[i])

  # Write.
  openxlsx::addWorksheet(wb, sheet)
  value_cols <- unlist(model_cols)
  value_style <- openxlsx::createStyle(fontName = "Consolas", fontSize = 10, halign = "right", numFmt = "@")
  openxlsx::addStyle(wb, sheet, value_style, rows = 3:max(note_rows), cols = value_cols, gridExpand = TRUE)
  for (cell in cells) {
    openxlsx::writeData(wb, sheet, cell$value, startCol = cell$col, startRow = cell$row)
  }
  openxlsx::writeData(wb, sheet, "Coefficients (log-odds)", startCol = 1, startRow = 1)
  openxlsx::writeData(wb, sheet, t(c("Variable", "Level")), startCol = 1, startRow = 2, colNames = FALSE)
  bold <- openxlsx::createStyle(textDecoration = "bold")
  openxlsx::addStyle(wb, sheet, bold, rows = 1, cols = 1)
  for (model in models) {
    cols <- model_cols[[model]]
    title <- if (model %in% names(LOGIT_TABLE_MODEL_TITLES)) LOGIT_TABLE_MODEL_TITLES[[model]] else model
    fill <- if (model %in% names(LOGIT_TABLE_MODEL_FILLS)) LOGIT_TABLE_MODEL_FILLS[[model]] else "#EDEDED"
    openxlsx::writeData(wb, sheet, title, startCol = cols[1], startRow = 1)
    openxlsx::mergeCells(wb, sheet, cols = cols, rows = 1)
    openxlsx::addStyle(wb, sheet, openxlsx::createStyle(textDecoration = "bold", halign = "center", fgFill = fill),
                       rows = 1, cols = cols, gridExpand = TRUE)
    openxlsx::writeData(wb, sheet, t(specs), startCol = cols[1], startRow = 2, colNames = FALSE)
  }
  header <- openxlsx::createStyle(textDecoration = "bold", halign = "center", border = "bottom")
  openxlsx::addStyle(wb, sheet, header, rows = 2, cols = seq_len(last_col), gridExpand = TRUE)
  openxlsx::addStyle(wb, sheet, openxlsx::createStyle(textDecoration = "bold", border = "bottom"),
                     rows = 2, cols = 1:2, gridExpand = TRUE)
  heading <- openxlsx::createStyle(textDecoration = "bold", fgFill = "#F2F2F2")
  openxlsx::addStyle(wb, sheet, heading, rows = c(block_rows, fit_heading), cols = seq_len(last_col),
                     gridExpand = TRUE, stack = TRUE)
  openxlsx::addStyle(wb, sheet, openxlsx::createStyle(fontColour = "#595959", fontSize = 9),
                     rows = note_rows, cols = 1, gridExpand = TRUE)

  # Font colours: grey without a star and dark orange with a minus sign, as in
  # the summary workbook ("~*" is a literal asterisk), plus dark green for a
  # significant positive coefficient (user, 2026-11-27). openxlsx gives a later
  # rule the higher priority, so grey beats both sign colours and orange beats
  # green on a significant negative. The LR tests get grey only.
  green <- openxlsx::createStyle(fontColour = "#006100")
  orange <- openxlsx::createStyle(fontColour = "#843C0C")
  grey <- openxlsx::createStyle(fontColour = "#BFBFBF")
  for (cols in model_cols) {
    openxlsx::conditionalFormatting(wb, sheet, cols = cols, rows = coefficient_rows,
                                    type = "contains", rule = "~*", style = green)
    openxlsx::conditionalFormatting(wb, sheet, cols = cols, rows = coefficient_rows,
                                    type = "contains", rule = "-", style = orange)
    for (rows_range in list(coefficient_rows, lr_rows)) {
      openxlsx::conditionalFormatting(wb, sheet, cols = cols, rows = rows_range,
                                      type = "notContains", rule = "~*", style = grey)
    }
  }

  openxlsx::setColWidths(wb, sheet, cols = 1:2, widths = c(40, 26))
  openxlsx::setColWidths(wb, sheet, cols = value_cols, widths = 13)
  openxlsx::setColWidths(wb, sheet, cols = setdiff(3:last_col, value_cols), widths = 2)
  openxlsx::freezePane(wb, sheet, firstActiveRow = 3, firstActiveCol = 3)
  invisible(list(rows = rows, coefficient_rows = coefficient_rows, model_cols = model_cols))
}
