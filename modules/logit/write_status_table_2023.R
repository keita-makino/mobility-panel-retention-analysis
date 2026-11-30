# Writes the counts and notes of create_status_table_2023() into a copy of
# the committee's template with rows labelled (column A) A3c-A3f below A3b,
# D and D1-D9 below C7a, and K5-K7 below K4. It also writes the text the
# template lacks for those rows and for A3a and A3b, the Total formula of
# every row it fills and the K1-K7 formulas, all found by row label, so they
# are right wherever the rows sit.

# Column B (status) and column C (arithmetic) text written over the template.
get_status_table_added_text <- function() {
  list(
    status = c(
      A3a = "\u2212 not finished, or OP with gc other than 1, 5 or blank",
      A3b = "\u2212 2021 residence unknown",
      A3c = "\u2212 OP respondent with a panel PID (not shown the recontact email question)",
      A3d = "\u2212 answered 2023 under another ID (2023 duplicate or email match)",
      A3e = "\u2212 OP with no gc (stopped by a quota part-way)",
      A3f = "\u2212 OP recoded as gc = 5 after fielding",
      D = "Estimation samples (Tables 3\u20135), within A4",
      D1 = "Model A: eligible",
      D2 = "\u2212 dropped for a missing predictor",
      D3 = "= Model A estimation sample",
      D4 = "Model B1: eligible (convenience and mail-online)",
      D5 = "\u2212 dropped for a missing predictor",
      D6 = "= Model B1 estimation sample",
      D7 = "Model B2: eligible (consented)",
      D8 = "\u2212 dropped for a missing predictor",
      D9 = "= Model B2 estimation sample"
    ),
    arithmetic = c(
      A4 = "A1 \u2212 A2 \u2212 A3a \u2212 A3b \u2212 A3c \u2212 A3d \u2212 A3e \u2212 A3f",
      D1 = "= A4",
      D3 = "D1 \u2212 D2",
      D4 = "A4, convenience and mail-online",
      D6 = "D4 \u2212 D5",
      D7 = "= B3",
      D9 = "D7 \u2212 D8"
    )
  )
}

# Row identities K1-K7: the first row minus the others (as in
# create_status_table_2023()).
get_status_table_identities <- function() {
  list(
    K1 = c("A1", "A2", "A3a", "A3b", "A3c", "A3d", "A3e", "A3f", "A4"),
    K2 = c("A4", "B1", "B2", "B3"),
    K3 = c("B3", "C1", "C2"),
    K4 = c("C2", "C3", "C4a", "C4b", "C4c", "C5", "C6", "C7"),
    K5 = c("D1", "D2", "D3"),
    K6 = c("D4", "D5", "D6"),
    K7 = c("D7", "D8", "D9")
  )
}

# One-line answers for the template's definition rows. NA leaves the cell blank.
get_status_table_definitions <- function() {
  c(
    Q1 = paste(
      "2021: home ZIP from the 2021 ZIP lookup file, matched to the California ZIP list in zipcodeR",
      "(missing, malformed or non-US ZIPs are A3b).",
      "2023: home_state in the retained 2023 file (geocoded home location, \"<state> <ZIP>\")."
    ),
    Q2 = paste(
      "Submitted Page 03, the first page of questions (attitudinal statements).",
      "Opening the link or seeing only the cover-letter page does not count."
    ),
    Q3 = paste(
      "Page E2 holds both the commute/school mode-frequency grid (E2) and the leisure mode-frequency grid (E3)",
      "on one page, so everyone who reaches it, non-workers included, submits it."
    ),
    Q4 = paste(
      "gc = 1 is a pass; a failed response gets a code greater than 1, one per reason",
      "(gc = 2: failed the early attention check; gc = 4: speeder, total duration under 735 s).",
      "Failing the early attention check ends the survey.",
      "gc is set only when the survey ends, so it is blank for anyone who stopped before the end."
    ),
    Q5 = paste(
      "2023 invitations used the UID assigned from the 2021 response (ExternalReference),",
      "so every 2023 record, complete or partial, carries the ID that links to 2021."
    )
  )
}

write_status_table_2023 <- function(
  result,
  template_path,
  output_path,
  definitions = get_status_table_definitions(),
  overwrite = FALSE,
  sheet = "Status table"
) {
  if (file.exists(output_path) && !overwrite) {
    stop("Output workbook exists. Set overwrite = TRUE to replace it.", call. = FALSE)
  }

  wb <- openxlsx::loadWorkbook(template_path)
  # Find each row by its label in column A so the layout can move. readWorkbook()
  # drops leading empty rows, so row numbers line up only if row 1 holds the title.
  template <- openxlsx::readWorkbook(
    wb, sheet,
    colNames = FALSE, skipEmptyRows = FALSE, skipEmptyCols = FALSE, cols = 1:6
  )
  if (!grepl("status table", as.character(template[1, 1]), ignore.case = TRUE)) {
    stop("Unexpected template layout: row 1 should hold the table title.", call. = FALSE)
  }
  label_row <- function(label) {
    r <- which(trimws(as.character(template[[1]])) == label)
    if (length(r) != 1L) stop("Template row label not found once: ", label, call. = FALSE)
    r
  }

  count_cols <- names(LOGIT_CHANNELS)
  changed_prefilled <- list()
  for (i in seq_len(nrow(result$table))) {
    label <- result$table$row[i]
    r <- label_row(label)
    new_values <- unlist(result$table[i, count_cols])
    old_values <- suppressWarnings(as.numeric(unlist(template[r, 4:6])))
    prefilled <- !is.na(old_values) & old_values != new_values
    if (any(prefilled)) {
      changed_prefilled[[label]] <- setNames(
        paste(old_values[prefilled], "->", new_values[prefilled]), count_cols[prefilled]
      )
    }
    openxlsx::writeData(wb, sheet, t(new_values), startCol = 4, startRow = r, colNames = FALSE)
    if (nzchar(result$table$notes[i])) {
      openxlsx::writeData(wb, sheet, result$table$notes[i], startCol = 8, startRow = r)
    }
  }
  for (q in names(definitions)[!is.na(definitions)]) {
    openxlsx::writeData(wb, sheet, definitions[[q]], startCol = 4, startRow = label_row(q))
  }

  # Text for the added rows, the Total of every filled row and the checks.
  added <- get_status_table_added_text()
  for (label in names(added$status)) {
    openxlsx::writeData(wb, sheet, added$status[[label]], startCol = 2, startRow = label_row(label))
  }
  for (label in names(added$arithmetic)) {
    openxlsx::writeData(wb, sheet, added$arithmetic[[label]], startCol = 3, startRow = label_row(label))
  }
  for (label in result$table$row) {
    r <- label_row(label)
    openxlsx::writeFormula(
      wb, sheet,
      x = sprintf("IFERROR(D%1$d+E%1$d+F%1$d,\"?\")", r), startCol = 7, startRow = r
    )
  }
  identities <- get_status_table_identities()
  for (check in names(identities)) {
    r <- label_row(check)
    rows <- vapply(identities[[check]], label_row, integer(1))
    openxlsx::writeData(
      wb, sheet, paste(identities[[check]], collapse = " \u2212 "),
      startCol = 2, startRow = r
    )
    for (col in LETTERS[4:7]) {
      openxlsx::writeFormula(
        wb, sheet,
        x = sprintf("IFERROR(%s,\"?\")", paste0(col, rows, collapse = "-")),
        startCol = match(col, LETTERS), startRow = r
      )
    }
  }

  dir.create(dirname(output_path), recursive = TRUE, showWarnings = FALSE)
  openxlsx::saveWorkbook(wb, output_path, overwrite = overwrite)
  invisible(changed_prefilled)
}
