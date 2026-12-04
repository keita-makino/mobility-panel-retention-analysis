# The disposition flow table of the chapter (Table 3.1) with the rows of the
# chapter's layout: I, A1-A5, A, B1, B2, B, C1-C3, C, each a Table 1 row or a
# sum of Table 1 rows, in the columns of create_status_table_longitudinal()
# (F-OP, F-CV, F-MO, first-time subtotal, L-OP, L-NO, Total). `table1` is the
# result of create_status_table_longitudinal(). A cell is NA where a row does
# not apply to a column (written as a dash). Stops when the row arithmetic
# (I - A1 - ... - A5 = A, A - B1 - B2 = B, B - C1 - C2 - C3 = C) does not hold
# in every column. C3 (screened out) includes Table 1 C6 (2023 status not
# resolved): user decision of 2026-12-03, for consenters whose 2023 attempts
# tie and disagree on screening, short of E2, with term = attentioncheck in
# the 2023 records (checked by hand); modules/logit/longitudinal_tables.R
# stops if C6 holds any other case.
#
# Usage:
#   flow_table <- get_disposition_flow_table(create_status_table_longitudinal(flow, status_table))
get_disposition_flow_table <- function(table1) {
  t1 <- table1$table
  columns <- c("OP", "Convenience", "Mail-online", "First-time subtotal", "L-OP", "L-Non-OP", "Total")
  # Sum of Table 1 rows; NA where none of them applies to the column.
  sum_rows <- function(rows) {
    if (!all(rows %in% t1$row)) {
      stop("Table 1 with L has no row ", paste(setdiff(rows, t1$row), collapse = ", "), ".", call. = FALSE)
    }
    parts <- as.matrix(t1[match(rows, t1$row), columns])
    out <- colSums(parts, na.rm = TRUE)
    out[colSums(!is.na(parts)) == 0] <- NA
    out
  }

  sources <- list(
    I = "A1",
    A1 = "A3a",
    A2 = c("A2", "A3b"),
    A3 = "A3c",
    A4 = "A3d",
    A5 = c("A3e", "A3f"),
    A = "A4",
    B1 = "B1",
    B2 = "B2",
    B = "B3",
    C1 = "C1",
    C2 = "C3",
    C3 = c("C4a", "C4b", "C4c", "C6"),
    C = "C7"
  )
  c6 <- sum_rows("C6")
  c6_columns <- c(
    "OP" = "F-OP", "Convenience" = "F-CV", "Mail-online" = "F-MO",
    "L-OP" = "L-OP", "L-Non-OP" = "L-NO"
  )
  c6_counts <- c6[names(c6_columns)]
  c6_counts <- c6_counts[!is.na(c6_counts) & c6_counts > 0]
  c6_note <- if (length(c6_counts)) {
    sprintf(
      paste(
        "C6: %s. Each had two equally advanced 2023 attempts, neither reaching E2, that disagree on gc",
        "and screening, so Table 1 leaves the status unresolved; the 2023 records show term =",
        "attentioncheck (checked by hand), so they count as screened out here."
      ),
      paste(sprintf("%s %d", c6_columns[names(c6_counts)], c6_counts), collapse = ", ")
    )
  } else {
    "C6 is 0 in every column."
  }
  labels <- c(
    I = "All responses",
    A1 = "Did not appropriately complete the 2021 wave",
    A2 = "Lived outside California or in an unknown ZIP code in 2021",
    A3 = "Identifier collection not allowed",
    A4 = "Duplicate email identified in the 2023 wave",
    A5 = "Other disqualification for Qualtrics responses",
    A = "Eligible for recontact (I-A1-...-A5)",
    B1 = "Did not provide email",
    B2 = "Opted out",
    B = "Consented (A-B1-B2)",
    C1 = "Did not return to the 2023 wave",
    C2 = "Quitted before reaching the threshold point",
    C3 = "Screened out in the 2023 wave",
    C = "Retained in the 2023 wave (B-C1-C2-C3)"
  )
  notes <- c(
    I = "Table 1 A1: all 2021 records of the column (longitudinal: recruitment source known).",
    A1 = paste(
      "Table 1 A3a: did not finish the 2021 survey (first-time OP: gc other than 1, 5 or blank;",
      "longitudinal: did not pass the 2021 screen). Applied first, so it covers every location."
    ),
    A2 = "Table 1 A2 + A3b: finished; 2021 home ZIP outside California, or missing or not a US ZIP.",
    A3 = paste(
      "Table 1 A3c: first-time OP with a panel PID, not shown the recontact email question.",
      "Does not apply to longitudinal respondents (no PID display logic in the 2021 longitudinal survey)."
    ),
    A4 = paste(
      "Table 1 A3d: answered 2023 under another ID (dropped from the team's 2023 file as a duplicate",
      "email, or 2021 email equal to that of a 2023 complete under another ID). Longitudinal: without",
      "the kept-side rule."
    ),
    A5 = paste(
      "Table 1 A3e + A3f: first-time OP with a blank gc (stopped by a quota) or recoded as gc = 5",
      "after fielding. Does not apply to longitudinal respondents."
    ),
    A = "Table 1 A4.",
    B1 = "Table 1 B1. Longitudinal: the email item is the gift-card contact.",
    B2 = "Table 1 B2. First-time OP were not asked. Longitudinal: the EN02 opt-out box.",
    B = "Table 1 B3.",
    C1 = "Table 1 C1: did not start the 2023 survey (includes any bounced invitations).",
    C2 = "Table 1 C3: started but broke off before the end.",
    C3 = paste0(
      "Table 1 C4a + C4b + C4c (early attention check, speeder, other) + C6 (2023 status not resolved). ",
      c6_note
    ),
    C = "Table 1 C7: in the team's retained 2023 file. Table 1 C5 is 0 in every column."
  )

  counts <- t(vapply(sources, sum_rows, numeric(length(columns))))
  colnames(counts) <- columns

  value <- function(r) {
    x <- counts[r, ]
    x[is.na(x)] <- 0
    x
  }
  zero_rows <- sum_rows("C5")
  zero_rows[is.na(zero_rows)] <- 0
  checks <- rbind(
    `I - A1 - A2 - A3 - A4 - A5 - A` = value("I") - value("A1") - value("A2") - value("A3") -
      value("A4") - value("A5") - value("A"),
    `A - B1 - B2 - B` = value("A") - value("B1") - value("B2") - value("B"),
    `B - C1 - C2 - C3 - C` = value("B") - value("C1") - value("C2") - value("C3") - value("C"),
    `Table 1 C5` = zero_rows
  )
  checks <- as_tibble(checks, rownames = "check")
  if (any(as.matrix(checks[-1]) != 0)) {
    print(checks)
    stop("The row arithmetic of the disposition flow table does not hold.", call. = FALSE)
  }

  table <- as_tibble(counts, rownames = "row") %>%
    mutate(
      label = unname(labels[row]),
      table1_rows = vapply(sources[row], paste, character(1), collapse = " + "),
      notes = unname(notes[row]),
      .after = row
    )
  table_notes <- c(
    table1$table_notes[1:2],
    "Each row is a Table 1 row or a sum of them (see the notes sheet); the first-time columns follow Table 1.",
    "- = does not apply. Total = the sum of the columns a row applies to."
  )

  list(table = table, table_notes = table_notes, checks = checks)
}
