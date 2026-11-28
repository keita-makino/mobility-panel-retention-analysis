# Writes the counts and notes of create_status_table_2023() into the
# committee's template.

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

  dir.create(dirname(output_path), recursive = TRUE, showWarnings = FALSE)
  openxlsx::saveWorkbook(wb, output_path, overwrite = overwrite)
  invisible(changed_prefilled)
}
