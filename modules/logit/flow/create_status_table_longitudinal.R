# Table 1 with the longitudinal columns: the Table 1 rows A1-C7a and D1-D9
# for first-time respondents by channel (OP, Convenience, Mail-online), their
# subtotal, longitudinal respondents by original recruitment (L-OP, L-Non-OP)
# and the total, plus rows E1-E4a that carry B3 to the ICLV estimation
# sample in every column. The longitudinal rules are those of the flow table
# (get_flow_panel()): A3d without its kept-side rule; A3c, A3e and A3f do not
# apply; the D rows are the logits, estimated on first-timers only.
# Longitudinal records whose recruitment source cannot be traced are in no
# column. `status_table` is create_status_table_2023(database, samples): the
# first-timer columns must equal it, or this stops. A cell is NA where a row
# does not apply to a column (written as a dash); Total is the sum of the
# columns the row applies to.
#
# Usage:
#   flow <- get_flow_panel(database, load_data())
#   result <- create_status_table_longitudinal(flow, status_table)

create_status_table_longitudinal <- function(flow, status_table) {
  f <- flow
  ft <- f$first_time
  in_table <- f$channel %in% c(FLOW_FIRST_TIME, FLOW_LONGITUDINAL)
  a3d_reasons <- c("2023 duplicate", "2023 email match")
  ca_finished <- f$finished & f$ca
  population <- f$population
  consented <- population & f$C %in% TRUE
  not_started <- f$status %in% c("NR", "ND")
  so <- f$status %in% "SO"
  rt <- f$status %in% "RT"
  named_reasons <- c("Early attention check", "Speeder")
  iclv_sample <- consented & f$iclv_in_data & f$iclv_complete
  first_time_only <- function(mask) structure(mask, not_applicable = FLOW_LONGITUDINAL)

  if (any(population & !in_table)) {
    stop("The population has records outside the table's columns.", call. = FALSE)
  }
  known_2023 <- c("ND", "NR", "BO", "SO", "IE", "RT")
  if (any(consented & !is.na(f$status) & !f$status %in% known_2023)) {
    stop("Unexpected 2023 status among consenters.", call. = FALSE)
  }
  if (!identical(iclv_sample, f$iclv_complete)) {
    stop("The ICLV estimation sample (eligible_iclv) is not within the consenters of the table.", call. = FALSE)
  }
  if (any(iclv_sample & !f$iclv_outcome %in% c(0, 1)) ||
    !identical(iclv_sample & f$iclv_outcome %in% 1, iclv_sample & rt)) {
    stop("The ICLV outcome differs from C7 (RT) in the ICLV estimation sample.", call. = FALSE)
  }

  rows <- list(
    A1 = in_table,
    A2 = in_table & f$finished & f$zip_status %in% "Outside CA",
    A3a = in_table & !f$finished,
    A3b = in_table & f$finished & f$zip_status %in% "Unknown",
    A3c = first_time_only(ft & ca_finished & f$exclusion %in% "OP PID"),
    A3d = in_table & ca_finished & f$exclusion %in% a3d_reasons,
    A3e = first_time_only(ft & ca_finished & f$gc_blank),
    A3f = first_time_only(ft & ca_finished & f$gc5 & is.na(f$exclusion)),
    A4 = population,
    B1 = population & f$D1 %in% FALSE,
    B2 = population & f$D2 %in% TRUE,
    B3 = consented,
    C1 = consented & not_started,
    C2 = consented & !not_started,
    C3 = consented & f$status %in% "BO",
    C4a = consented & so & f$reason %in% "Early attention check",
    C4b = consented & so & f$reason %in% "Speeder",
    C4c = consented & so & !f$reason %in% named_reasons,
    C5 = consented & f$status %in% "IE",
    C6 = consented & is.na(f$status),
    C7 = consented & rt,
    C7a = consented & rt & f$ca_2023 %in% FALSE
  )
  e_rows <- list(
    E1 = consented,
    E2 = consented & !f$iclv_in_data,
    E3 = consented & f$iclv_in_data & !f$iclv_complete,
    E4 = iclv_sample,
    E4a = iclv_sample & f$iclv_outcome %in% 1
  )
  labels <- c(
    A1 = "All 2021 records (recruitment source known)",
    A2 = "Finished; lived outside California in 2021",
    A3a = "Did not finish the 2021 survey (OP: gc other than 1, 5 or blank)",
    A3b = "Finished; 2021 residence unknown (ZIP missing or not a US ZIP)",
    A3c = "OP panel PID: not shown the recontact question",
    A3d = "Answered 2023 under another ID (2023 duplicate or email match)",
    A3e = "OP with a blank gc (stopped by a quota)",
    A3f = "OP recoded as gc = 5 after fielding",
    A4 = "Population (A1 - A2 - A3a-A3f)",
    B1 = "Did not provide an email (NE)",
    B2 = "Opted out (OO)",
    B3 = "Consented to recontact",
    C1 = "Did not start the 2023 survey (NR)",
    C2 = "Started the 2023 survey",
    C3 = "Broke off before the end (BO)",
    C4a = "Screened out: early attention check",
    C4b = "Screened out: speeder",
    C4c = "Screened out: other",
    C5 = "Ineligible (IE)",
    C6 = "Not yet classified",
    C7 = "Retained in the 2023 wave (RT)",
    C7a = "RT living outside California in 2023",
    D1 = "Model A: eligible (A4)",
    D2 = "Model A: dropped for a missing predictor",
    D3 = "Model A: estimation sample",
    D4 = "Model B1: eligible (A4, convenience and mail-online)",
    D5 = "Model B1: dropped for a missing predictor",
    D6 = "Model B1: estimation sample",
    D7 = "Model B2: eligible (B3)",
    D8 = "Model B2: dropped for a missing predictor",
    D9 = "Model B2: estimation sample",
    E1 = "ICLV: consented (B3)",
    E2 = "ICLV: no ICLV values (refused under the ICLV's own rule)",
    E3 = "ICLV: dropped for a missing ICLV model variable",
    E4 = "ICLV estimation sample",
    E4a = "ICLV: retained in 2023 (outcome = 1)"
  )

  count_row <- function(mask) {
    n <- vapply(
      c(FLOW_FIRST_TIME, FLOW_LONGITUDINAL),
      function(g) sum(mask & f$channel %in% g),
      numeric(1)
    )
    out <- c(
      n[FLOW_FIRST_TIME],
      `First-time subtotal` = sum(n[FLOW_FIRST_TIME]),
      n[FLOW_LONGITUDINAL],
      Total = sum(n)
    )
    blank <- attr(mask, "not_applicable")
    if (length(blank)) {
      out[blank] <- NA
    }
    out
  }
  counts <- t(vapply(rows, count_row, numeric(7)))

  # D rows: the logits, first-timers only, as in Table 1.
  t1 <- status_table$table
  d_names <- paste0("D", 1:9)
  d_counts <- t(vapply(d_names, function(r) {
    n <- unlist(t1[t1$row == r, FLOW_FIRST_TIME])
    if (length(n) != length(FLOW_FIRST_TIME)) {
      stop("Table 1 has no row ", r, ".", call. = FALSE)
    }
    c(n, `First-time subtotal` = sum(n), `L-OP` = NA, `L-Non-OP` = NA, Total = sum(n))
  }, numeric(7)))
  counts <- rbind(counts, d_counts, t(vapply(e_rows, count_row, numeric(7))))
  colnames(counts) <- c(FLOW_FIRST_TIME, "First-time subtotal", FLOW_LONGITUDINAL, "Total")

  # First-timer columns against Table 1, every row A1-D9.
  t1_rows <- c(names(rows), d_names)
  comparison <- t(vapply(t1_rows, function(r) {
    t1_row <- t1[t1$row == r, ]
    if (nrow(t1_row) != 1) {
      stop("Table 1 has no single row ", r, ".", call. = FALSE)
    }
    c(
      counts[r, FLOW_FIRST_TIME] - unlist(t1_row[FLOW_FIRST_TIME]),
      `First-time subtotal` = counts[r, "First-time subtotal"] - t1_row$Total
    )
  }, numeric(4)))
  comparison <- as_tibble(comparison, rownames = "row")
  if (any(as.matrix(comparison[-1]) != 0)) {
    print(comparison)
    stop("The first-timer columns differ from Table 1.", call. = FALSE)
  }

  # Row identities for every column (0 = holds).
  value <- function(r) {
    x <- counts[r, ]
    x[is.na(x)] <- 0
    x
  }
  consent_unknown <- population & is.na(f$C)
  checks <- rbind(
    K1 = value("A1") - value("A2") - value("A3a") - value("A3b") - value("A3c") -
      value("A3d") - value("A3e") - value("A3f") - value("A4"),
    `K2 (with consent unknown)` = value("A4") - value("B1") - value("B2") - value("B3") -
      count_row(consent_unknown),
    K3 = value("B3") - value("C1") - value("C2"),
    K4 = value("C2") - value("C3") - value("C4a") - value("C4b") - value("C4c") -
      value("C5") - value("C6") - value("C7"),
    K5 = value("D1") - value("D2") - value("D3"),
    K6 = value("D4") - value("D5") - value("D6"),
    K7 = value("D7") - value("D8") - value("D9"),
    `K8 (E1 - B3)` = value("E1") - value("B3"),
    K9 = value("E1") - value("E2") - value("E3") - value("E4"),
    `K10 (E4a - C7 within E4)` = value("E4a") - count_row(iclv_sample & rt)
  )
  checks <- as_tibble(checks, rownames = "check")
  if (any(as.matrix(checks[-1]) != 0)) {
    print(checks)
    stop("The row identities of the table do not hold.", call. = FALSE)
  }

  # Notes. First-timers keep the Table 1 notes.
  n_of <- function(mask) sum(mask)
  lg <- f$channel %in% FLOW_LONGITUDINAL
  does_not_apply_op <- "Does not apply: a rule for first-time OP records only."
  notes_longitudinal <- c(
    A1 = paste(
      "All 2021 longitudinal records whose original recruitment is known (L-OP: opinion panel; L-NO:",
      "2018 paper, i.e. mail-online and mail-mail, and convenience)."
    ),
    A2 = "Finished = passed the 2021 screen (Finished; gc is not used for longitudinal records).",
    A3a = "Did not pass the 2021 screen (not finished).",
    A3c = paste(
      "Does not apply: the 2021 longitudinal survey has no PID display logic and shows the opt-out",
      "item (EN02) to everyone."
    ),
    A3d = sprintf(
      paste(
        "The first-timer rules (2023 duplicate %d, email match %d) without the kept-side rule: the team's",
        "2023 dedup keeps the earlier response and the longitudinal survey launched first, so a retained",
        "longitudinal response is the respondent's own."
      ),
      n_of(rows$A3d & lg & f$exclusion %in% "2023 duplicate"),
      n_of(rows$A3d & lg & f$exclusion %in% "2023 email match")
    ),
    A3e = does_not_apply_op,
    A3f = does_not_apply_op,
    A4 = "A1 - A2 - A3a - A3b - A3d.",
    B1 = "Did not enter the 2021 email (the gift-card contact item, shown when version = l).",
    B2 = "Entered the email and checked the EN02 opt-out box.",
    B3 = paste0(
      "Email given and not opted out, the rule of convenience and mail-online.",
      if (n_of(consent_unknown & lg)) {
        sprintf(" Consent unknown (email lookup not matched) for %d; they are in no B row.", n_of(consent_unknown & lg))
      } else {
        ""
      }
    ),
    C1 = "The 2023 status rules of first-timers (assign_status_2023()) apply to every C row.",
    D1 = "Does not apply: the logits are estimated on first-timers only (D1-D9)."
  )
  notes_all <- c(
    E1 = "All columns: B3.",
    E2 = paste(
      "All columns: consented under the rule here but refused under the ICLV's own rule",
      "(recode_retention()), so the current build has no ICLV values."
    ),
    E3 = paste(
      "All columns: the ICLV rule (filter_data()) drops a respondent when any iv_, dv_ or att_ variable",
      "is missing; not the logit rule of a missing category."
    ),
    E4 = "All columns: eligible_iclv, the sample modules/iclv/iclv.R estimates on.",
    E4a = "All columns: ICLV outcome dv_retention = 1; equals C7 (RT) within E4."
  )
  row_names <- rownames(counts)
  t1_notes <- setNames(t1$notes, t1$row)
  table <- as_tibble(counts, rownames = "row") %>%
    mutate(
      label = unname(labels[row]),
      notes_first_time = unname(coalesce(t1_notes[row], notes_all[row], "")),
      notes_longitudinal = unname(coalesce(notes_longitudinal[row], "")),
      .after = row
    )

  unknown <- f$channel %in% "L, source unknown"
  table_notes <- c(
    paste(
      "Columns: F = first-time respondents by 2021 recruitment channel (OP = opinion panel, CV = convenience,",
      "MO = mail-online); L = longitudinal respondents by original recruitment (L-OP: opinion panel;",
      "L-NO: 2018 paper, i.e. mail-online and mail-mail, and convenience)."
    ),
    sprintf(
      paste(
        "In no column: %d longitudinal records whose recruitment source cannot be traced (%d of them finished",
        "and lived in California in 2021). Mail-mail respondents recruited in 2021 are not in the 2021 data file."
      ),
      n_of(unknown), n_of(unknown & ca_finished)
    ),
    paste(
      "The first-time columns equal Table 1 in every row A1-D9 (notes as in Table 1). Rows E1-E4a are new:",
      "B3 carried to the ICLV estimation sample, for every column."
    ),
    "- = does not apply. Total = the sum of the columns a row applies to."
  )

  list(
    table = table,
    table_notes = table_notes,
    checks = checks,
    table1_comparison = comparison
  )
}
