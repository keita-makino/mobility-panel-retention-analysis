# Formatted coefficient sheet in the layout of the user's earlier ICLV summary
# workbook: variable, level, then for each model and specification the
# log-odds to 4 significant figures and the robust t-statistic to 2, in place
# of standard errors and stars (the committee's reporting format). The cells
# are numbers. Conditional formatting colours the font from the t in the same
# row (grey for |t| < 1.645, green or orange for a positive or negative value
# beyond it), so the colour follows a value that is edited by hand. Built from
# the logit result object (modules/logit/logit.R) only; no data are read.
# Tables 3, 4 and 4a are this sheet for a subset of models and
# specifications, with the M2 marginal effects in Tables 3 and 4.

LOGIT_TABLE_MODEL_TITLES <- c(
  A = "Model A: returned (all first-timers)",
  B1 = "Model B1: consented (convenience and mail-online only)",
  B2 = "Model B2: returned (consenters)"
)
LOGIT_TABLE_MODEL_FILLS <- c(A = "#DDEBF7", B1 = "#E2EFDA", B2 = "#FCE4D6")

# A value rounded to `digits` significant figures and the Excel number format
# that shows them with trailing zeros: 4 digits give -0.6213 ("0.0000"),
# 0.05000 ("0.00000") and 12.35 ("0.00").
get_significant_cell <- function(x, digits) {
  if (!is.finite(x)) {
    return(list(value = NA_real_, format = NULL))
  }
  rounded <- signif(x, digits)
  magnitude <- if (rounded == 0) 0 else floor(log10(abs(rounded)))
  decimals <- max(0, digits - 1 - magnitude)
  format <- if (decimals > 0) paste0("0.", strrep("0", decimals)) else "0"
  list(value = rounded, format = format)
}

# Short form of a fit's problems for the table (see fit_logit()); the Fit
# sheet keeps the full text.
get_fit_problem_label <- function(x) {
  if (identical(x, "none")) {
    return("none")
  }
  parts <- strsplit(x, "; ", fixed = TRUE)[[1]]
  short <- ifelse(
    grepl("numerically 0 or 1", parts, fixed = TRUE),
    "separation",
    ifelse(parts %in% c("not converged", "boundary solution"), sub(" solution$", "", parts), "warning")
  )
  paste(unique(short), collapse = ", ")
}

# "1_to_2_days" -> "1-2 days", "3_plus" -> "3+", "less_than_weekly" -> "Less than weekly".
format_level_label <- function(x) {
  x <- gsub("_to_", "-", x, fixed = TRUE)
  x <- gsub("_plus", "+", x, fixed = TRUE)
  x <- gsub("_", " ", x, fixed = TRUE)
  paste0(toupper(substring(x, 1, 1)), substring(x, 2))
}

# Variable, level and base of each coefficient, read from the M2 marginal
# effect labels ("variable: level vs base"; a numeric predictor is its name).
# The key is the coefficient name with its base: B1's channel coefficients
# have the names of A's but compare with mail-online, so they get own rows.
get_coefficient_terms <- function(fit) {
  ame <- fit$marginal_effects_pp$term
  is_factor <- grepl(": ", ame, fixed = TRUE)
  variable <- ifelse(is_factor, sub(":.*$", "", ame), ame)
  level <- ifelse(is_factor, sub("^[^:]+: (.+) vs .+$", "\\1", ame), NA_character_)
  base <- ifelse(is_factor, sub("^[^:]+: .+ vs (.+)$", "\\1", ame), NA_character_)
  term <- ifelse(is_factor, paste0(variable, level), variable)
  data.frame(key = paste(term, base, sep = " | "), term, variable, level, base)
}

# The rows of the models in `result` and the specifications in `specs`.
get_coefficient_table_rows <- function(result, specs = c("M0", "M1", "M2")) {
  fits <- result$models
  terms <- unique(do.call(rbind, lapply(fits, get_coefficient_terms)))
  if (anyDuplicated(terms$key)) {
    stop("A coefficient name and base stand for different variables or levels.", call. = FALSE)
  }
  used <- unique(unlist(lapply(fits, function(fit) lapply(fit$coefficients[specs], `[[`, "term"))))
  unlabelled <- setdiff(used, c("(Intercept)", terms$term))
  if (length(unlabelled)) {
    stop(
      "Coefficients without a variable and level: ",
      paste(unlabelled, collapse = ", "),
      call. = FALSE
    )
  }
  terms <- terms[terms$term %in% used, , drop = FALSE]
  spec <- result$specification
  m2_order <- unique(unlist(lapply(fits, function(fit) fit$coefficients$M2$term)))
  # Within a variable, the rows of one base stay together, in the model order.
  group <- paste(terms$variable, terms$base)
  terms <- terms[
    order(
      match(terms$variable, spec$variable),
      match(group, unique(group)),
      match(terms$term, m2_order)
    ),
    ,
    drop = FALSE
  ]
  if (anyNA(match(terms$variable, spec$variable))) {
    stop("Coefficients for variables outside the specification.", call. = FALSE)
  }

  zero_fill <- CONFIG$LOGIT_SPECS$zero_fill
  label_of <- function(variable) {
    parent <- names(zero_fill)[zero_fill == variable]
    if (length(parent)) {
      return(paste0(label_of(parent), ", missing dummy"))
    }
    definition <- get_variable_definitions_by_names(variable)
    if (length(definition)) definition[[1]]$label else variable
  }
  dummy <- terms$level %in% "TRUE" & terms$base %in% "FALSE"
  first <- !duplicated(paste(terms$variable, terms$base))
  labels <- vapply(terms$variable, label_of, character(1))
  with_base <- !(is.na(terms$base) | dummy)
  terms$variable_label <- ifelse(
    first,
    ifelse(
      with_base,
      paste0(labels, " (base: ", format_level_label(terms$base), ")"),
      labels
    ),
    ""
  )
  terms$level_label <- ifelse(is.na(terms$level) | dummy, "", format_level_label(terms$level))
  block <- sub(" \\(M[0-9]\\)$", "", spec$block[match(terms$variable, spec$variable)])
  terms$block <- paste0(toupper(substring(block, 1, 1)), substring(block, 2))
  rbind(
    data.frame(
      key = "(Intercept)", term = "(Intercept)", variable = NA, level = NA, base = NA,
      variable_label = "Intercept", level_label = "", block = NA
    ),
    terms
  )
}

# One sheet for the models in `result$models` and the specifications in
# `specs` (Tables 3, 4 and 4a pass a subset). With `marginal_effects`, M2 also
# gets its average marginal effects (percentage points) and their 95%
# confidence intervals; with `lr_tests`, the likelihood-ratio tests follow
# the fit rows. The defaults give the all-model sheet.
write_logit_coefficient_table <- function(
  wb,
  sheet,
  result,
  specs = c("M0", "M1", "M2"),
  marginal_effects = FALSE,
  lr_tests = TRUE,
  title = "Coefficients (log-odds) and robust t-statistics"
) {
  fits <- result$models
  models <- names(fits)
  m2 <- match("M2", specs)
  with_ame <- marginal_effects && !is.na(m2)
  lr_tests <- lr_tests && !is.na(m2)
  rows <- get_coefficient_table_rows(result, specs)
  # The rows (coefficient and base) each model fills.
  model_keys <- lapply(fits, function(fit) c("(Intercept)", get_coefficient_terms(fit)$key))

  # Columns: variable, level, then a coefficient and a t column for each
  # specification per model (and for M2 with marginal effects, the AME and
  # its interval), with an empty column between models.
  spec_widths <- ifelse(with_ame & specs == "M2", 5L, 2L)
  offsets <- cumsum(c(0L, spec_widths))[seq_along(specs)]
  width <- sum(spec_widths)
  model_cols <- lapply(seq_along(models), function(i) {
    2L + (i - 1L) * (width + 1L) + seq_len(width)
  })
  names(model_cols) <- models
  coefficient_col <- function(model, j) model_cols[[model]][offsets[j] + 1L]
  t_col <- function(model, j) model_cols[[model]][offsets[j] + 2L]
  ame_cols <- function(model) model_cols[[model]][offsets[m2] + 3:5]
  last_col <- max(unlist(model_cols))

  # Body: a block heading before the first row of each block. A cell with a
  # format is a number shown with that Excel number format.
  block_rows <- integer()
  coefficient_rows <- integer()
  r <- 3L
  previous_block <- ""
  cells <- list()
  add_number <- function(row, col, number) {
    cells[[length(cells) + 1L]] <<- c(list(row = row, col = col), number)
  }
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
      if (!rows$key[i] %in% model_keys[[model]]) next
      for (j in seq_along(specs)) {
        coefficients <- fits[[model]]$coefficients[[specs[j]]]
        k <- match(rows$term[i], coefficients$term)
        if (!is.na(k)) {
          add_number(r, coefficient_col(model, j), get_significant_cell(coefficients$estimate[k], 4))
          add_number(r, t_col(model, j), get_significant_cell(coefficients$robust_t[k], 2))
        }
      }
      # AMEs are in the order of get_coefficient_terms(); none for the intercept.
      if (with_ame) {
        ame <- fits[[model]]$marginal_effects_pp
        k <- match(rows$key[i], get_coefficient_terms(fits[[model]])$key)
        if (!is.na(k)) {
          values <- c(ame$estimate[k], ame$conf_low[k], ame$conf_high[k])
          for (m in 1:3) {
            add_number(r, ame_cols(model)[m], list(value = round(values[m], 2), format = "0.00"))
          }
        }
      }
    }
  }

  # Model fit and likelihood-ratio tests.
  r <- r + 2L
  fit_heading <- r
  cells[[length(cells) + 1L]] <- list(row = r, col = 1L, value = "Model fit")
  fit_rows <- c(
    Individuals = "n",
    Observations = "n",
    `Estimated parameters` = "parameters",
    `Events (outcome = 1)` = "events",
    `Log-likelihood at zero` = "ll_zero",
    `Log-likelihood, constants only` = "ll_constants",
    `Log-likelihood at convergence` = "log_likelihood",
    `Rho-squared vs zero` = "rho2_zero",
    `Adjusted rho-squared vs zero` = "adj_rho2_zero",
    `McFadden rho-squared (vs constants)` = "mcfadden_r2",
    `Adjusted rho-squared vs constants` = "adj_rho2_constants",
    AIC = "aic",
    BIC = "bic"
  )
  fit_decimals <- c(
    n = 0,
    parameters = 0,
    events = 0,
    ll_zero = 3,
    ll_constants = 3,
    log_likelihood = 3,
    rho2_zero = 4,
    adj_rho2_zero = 4,
    mcfadden_r2 = 4,
    adj_rho2_constants = 4,
    aic = 2,
    bic = 2
  )
  for (label in names(fit_rows)) {
    r <- r + 1L
    statistic <- fit_rows[[label]]
    decimals <- fit_decimals[[statistic]]
    format <- if (decimals > 0) paste0("0.", strrep("0", decimals)) else "0"
    cells[[length(cells) + 1L]] <- list(row = r, col = 1L, value = label)
    for (model in models) {
      fit <- fits[[model]]$fit
      for (j in seq_along(specs)) {
        value <- fit[[statistic]][match(specs[j], fit$specification)]
        add_number(r, coefficient_col(model, j), list(value = round(value, decimals), format = format))
      }
    }
  }
  r <- r + 1L
  cells[[length(cells) + 1L]] <- list(row = r, col = 1L, value = "Fit problems")
  for (model in models) {
    fit <- fits[[model]]$fit
    for (j in seq_along(specs)) {
      problems <- fit$fit_problems[match(specs[j], fit$specification)]
      cells[[length(cells) + 1L]] <- list(
        row = r, col = coefficient_col(model, j), value = get_fit_problem_label(problems)
      )
    }
  }
  lr_labels <- c(
    `All travel` = "LR test, all travel (M2 vs M1)", V = "LR test, travel V removed from M2",
    S = "LR test, travel S removed from M2", O = "LR test, travel O removed from M2"
  )
  lr_rows <- integer()
  last_value_row <- r
  for (comparison in if (lr_tests) names(lr_labels)) {
    r <- r + 1L
    lr_rows <- c(lr_rows, r)
    cells[[length(cells) + 1L]] <- list(row = r, col = 1L, value = lr_labels[[comparison]])
    cells[[length(cells) + 1L]] <- list(row = r, col = 2L, value = "chi2 (df); p")
    for (model in models) {
      tests <- fits[[model]]$likelihood_ratio_tests
      k <- match(comparison, tests$comparison)
      if (is.na(k)) next
      cells[[length(cells) + 1L]] <- list(
        row = r, col = coefficient_col(model, m2),
        value = sprintf("%.2f (%d)", tests$statistic[k], as.integer(tests$df[k]))
      )
      if (tests$p_value[k] < 0.001) {
        cells[[length(cells) + 1L]] <- list(row = r, col = t_col(model, m2), value = "<0.001")
      } else {
        add_number(r, t_col(model, m2), get_significant_cell(tests$p_value[k], 2))
      }
    }
    last_value_row <- r
  }
  r <- r + 2L
  # Notes on what the sheet shows: the LR, B1, events and AME notes depend on
  # the models and columns in it.
  returned <- intersect(c("A", "B2"), models)
  events <- c(
    if (length(returned)) paste("returned in", paste(returned, collapse = " and ")),
    if ("B1" %in% models) "consented in B1"
  )
  notes <- c(
    paste(
      "Coef.: log-odds of the outcome to 4 significant figures;",
      "t: robust (HC0) t-statistic to 2 significant figures."
    ),
    if (lr_tests) {
      paste(
        "Font colour from the t shown: green t >= 1.645, orange t <= -1.645 (p < 0.1, two-sided),",
        "grey otherwise. LR tests: chi2 (df) in the M2 Coef. column and the p-value in its t column;",
        "grey = p >= 0.1."
      )
    } else {
      paste(
        "Font colour of Coef. and t from the t shown: green t >= 1.645, orange t <= -1.645",
        "(p < 0.1, two-sided), grey otherwise."
      )
    },
    if (with_ame) {
      paste(
        "AME: average marginal effect in M2, in percentage points, with its robust 95% confidence",
        "interval, to 2 decimals: a level against the base, or for income one unit of the log ratio.",
        "Commute frequency, commute distance and working or studying at home: among those working or",
        "studying. Working or studying: with those three at their base level."
      )
    },
    "M0: channel only; M1: + controls; M2: + travel groups V, S and O. Base category in parentheses.",
    if ("B1" %in% models) {
      paste(
        "B1: convenience and mail-online only, with mail-online as the base channel. OP had no",
        "consent decision: OP respondents with a panel ID were not shown the email question (and",
        "are excluded), and the others could not finish without an email, so every OP respondent",
        "in the population consented."
      )
    },
    paste0("Events (outcome = 1): ", paste(events, collapse = ", "), "."),
    paste(
      "Fit problems: separation = fitted probabilities numerically 0 or 1 (glm's warning).",
      "Estimates are shown as estimated; no variable is dropped and no level merged. A blank",
      "cell for a level of a variable in the model: the sample has no case at that level.",
      "Full text in the Fit sheet (fit_problems, levels_without_cases)."
    ),
    "Income relative to rent: a missing income band is set to 0 with the missing dummy.",
    paste(
      "Fit as in Apollo: LL at zero = every probability 0.5; adjusted rho-squared",
      "vs zero = 1 - (LL - K) / LL(0), vs constants = 1 - (LL - K + 1) / LL(C);",
      "AIC = -2 LL + 2 K; BIC = -2 LL + K ln(N). One observation per individual."
    ),
    if (with_ame) {
      paste(
        "Standard errors, confidence intervals and unrounded values are in the Coefficients,",
        "Marginal effects (M2) and Fit sheets."
      )
    } else {
      "Standard errors, confidence intervals and unrounded values are in the Coefficients and Fit sheets."
    }
  )
  note_rows <- r + seq_along(notes) - 1L
  for (i in seq_along(notes)) {
    cells[[length(cells) + 1L]] <- list(row = note_rows[i], col = 1L, value = notes[i])
  }

  # Write.
  openxlsx::addWorksheet(wb, sheet)
  value_cols <- unlist(model_cols)
  value_style <- function(format = "GENERAL") {
    openxlsx::createStyle(
      fontName = "Consolas",
      fontSize = 10,
      halign = "right",
      numFmt = format
    )
  }
  openxlsx::addStyle(
    wb, sheet, value_style(),
    rows = 4:last_value_row, cols = value_cols, gridExpand = TRUE
  )
  for (cell in cells) {
    openxlsx::writeData(wb, sheet, cell$value, startCol = cell$col, startRow = cell$row)
  }
  formats <- vapply(
    cells,
    function(cell) if (is.null(cell$format)) NA_character_ else cell$format,
    character(1)
  )
  for (format in unique(formats[!is.na(formats)])) {
    at <- cells[formats %in% format]
    openxlsx::addStyle(
      wb, sheet, value_style(format),
      rows = vapply(at, function(cell) as.numeric(cell$row), numeric(1)),
      cols = vapply(at, function(cell) as.numeric(cell$col), numeric(1)),
      gridExpand = FALSE
    )
  }
  openxlsx::writeData(wb, sheet, title, startCol = 1, startRow = 1)
  openxlsx::writeData(
    wb, sheet, t(c("Variable", "Level")),
    startCol = 1, startRow = 3, colNames = FALSE
  )
  bold <- openxlsx::createStyle(textDecoration = "bold")
  openxlsx::addStyle(wb, sheet, bold, rows = 1, cols = 1)
  for (model in models) {
    cols <- model_cols[[model]]
    model_title <- LOGIT_TABLE_MODEL_TITLES[[model]]
    fill <- LOGIT_TABLE_MODEL_FILLS[[model]]
    openxlsx::writeData(wb, sheet, model_title, startCol = cols[1], startRow = 1)
    openxlsx::mergeCells(wb, sheet, cols = cols, rows = 1)
    openxlsx::addStyle(
      wb, sheet,
      openxlsx::createStyle(textDecoration = "bold", halign = "center", fgFill = fill),
      rows = 1, cols = cols, gridExpand = TRUE
    )
    for (j in seq_along(specs)) {
      spec_cols <- c(coefficient_col(model, j), t_col(model, j))
      openxlsx::writeData(wb, sheet, specs[j], startCol = spec_cols[1], startRow = 2)
      openxlsx::mergeCells(wb, sheet, cols = spec_cols, rows = 2)
      openxlsx::writeData(
        wb, sheet, t(c("Coef.", "t")),
        startCol = spec_cols[1], startRow = 3, colNames = FALSE
      )
    }
    if (with_ame) {
      openxlsx::writeData(wb, sheet, "M2 AME (pp)", startCol = ame_cols(model)[1], startRow = 2)
      openxlsx::mergeCells(wb, sheet, cols = ame_cols(model), rows = 2)
      openxlsx::writeData(
        wb, sheet, t(c("AME", "95% low", "95% high")),
        startCol = ame_cols(model)[1], startRow = 3, colNames = FALSE
      )
    }
  }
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
    rows = c(block_rows, fit_heading), cols = seq_len(last_col),
    gridExpand = TRUE, stack = TRUE
  )
  openxlsx::addStyle(wb, sheet, openxlsx::createStyle(fontColour = "#595959", fontSize = 9),
    rows = note_rows, cols = 1, gridExpand = TRUE
  )

  # Font colours from the t in the same row ($ fixes its column, so the rule
  # covers the coefficient and its t): dark green for t >= 1.645, dark orange
  # for t <= -1.645 and grey otherwise, as the summary workbook coloured a
  # coefficient with or without a star. A blank cell counts as 0 and stays
  # grey. The LR tests are grey when the p-value is a number of 0.1 or more
  # ("<0.001" is text, which Excel would rank above any number).
  green <- openxlsx::createStyle(fontColour = "#006100")
  orange <- openxlsx::createStyle(fontColour = "#843C0C")
  grey <- openxlsx::createStyle(fontColour = "#BFBFBF")
  for (model in models) {
    for (j in seq_along(specs)) {
      t_ref <- paste0("$", openxlsx::int2col(t_col(model, j)), min(coefficient_rows))
      rules <- list(
        list(rule = paste0(t_ref, ">=1.645"), style = green),
        list(rule = paste0(t_ref, "<=-1.645"), style = orange),
        list(rule = paste0("ABS(", t_ref, ")<1.645"), style = grey)
      )
      for (rule in rules) {
        openxlsx::conditionalFormatting(wb, sheet,
          cols = c(coefficient_col(model, j), t_col(model, j)), rows = coefficient_rows,
          type = "expression", rule = rule$rule, style = rule$style
        )
      }
    }
    if (lr_tests) {
      p_ref <- paste0("$", openxlsx::int2col(t_col(model, m2)), min(lr_rows))
      openxlsx::conditionalFormatting(wb, sheet,
        cols = c(coefficient_col(model, m2), t_col(model, m2)), rows = lr_rows,
        type = "expression", rule = paste0("AND(ISNUMBER(", p_ref, "),", p_ref, ">=0.1)"),
        style = grey
      )
    }
  }

  coefficient_cols <- unlist(lapply(models, function(model) {
    vapply(seq_along(specs), function(j) coefficient_col(model, j), integer(1))
  }))
  openxlsx::setColWidths(wb, sheet, cols = 1:2, widths = c(40, 26))
  openxlsx::setColWidths(wb, sheet, cols = coefficient_cols, widths = 11)
  all_ame_cols <- if (with_ame) unlist(lapply(models, ame_cols)) else integer()
  openxlsx::setColWidths(wb, sheet, cols = setdiff(value_cols, c(coefficient_cols, all_ame_cols)), widths = 7)
  if (with_ame) openxlsx::setColWidths(wb, sheet, cols = all_ame_cols, widths = 9)
  openxlsx::setColWidths(wb, sheet, cols = setdiff(3:last_col, value_cols), widths = 2)
  openxlsx::freezePane(wb, sheet, firstActiveRow = 4, firstActiveCol = 3)
  # Where each value sits, for checks.
  columns <- do.call(rbind, lapply(models, function(model) {
    do.call(rbind, lapply(seq_along(specs), function(j) {
      kinds <- c("coefficient", "t", if (with_ame && specs[j] == "M2") c("ame", "conf_low", "conf_high"))
      data.frame(model, spec = specs[j], kind = kinds, col = model_cols[[model]][offsets[j] + seq_along(kinds)])
    }))
  }))
  invisible(list(
    rows = rows, coefficient_rows = coefficient_rows, model_cols = model_cols,
    columns = columns, lr_rows = lr_rows
  ))
}
