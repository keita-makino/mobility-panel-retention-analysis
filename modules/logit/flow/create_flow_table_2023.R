# The Chapter 3 flow table (the replacement of Table 3.1): from the 2021
# respondents to the logit and ICLV estimation samples, in one table with
# the columns OP, Convenience, Mail-online, first-timer subtotal, L-OP,
# L-Non-OP and Total. `flow` comes from get_flow_panel(), `samples` are the
# Model A, B1 and B2 estimation samples (get_logit_estimation_sample()) and
# `status_table` is create_status_table_2023(database, samples): the
# first-timer columns must equal the committee's Table 1, or this stops.
#
# Returns the short table with a note per row, the Table 1 rows for every
# column (detail), the L-Non-OP split, the column arithmetic checks and the
# first-timer comparison with Table 1. A cell is NA where a row does not
# apply to a column (written as a dash).
#
# Usage:
#   flow <- get_flow_panel(database, load_data())
#   result <- create_flow_table_2023(flow, samples, status_table, database)

FLOW_FIRST_TIME <- c("OP", "Convenience", "Mail-online")
FLOW_LONGITUDINAL <- c("L-OP", "L-Non-OP")

create_flow_table_2023 <- function(flow, samples, status_table, database) {
  a3d_reasons <- c("2023 duplicate", "2023 email match")
  for (model in c("A", "B1", "B2")) {
    if (length(samples[[model]]$used_rows) != nrow(flow)) {
      stop("The Model ", model, " sample does not line up with the flow panel.", call. = FALSE)
    }
  }

  f <- flow
  ft <- f$first_time
  lg <- f$channel %in% FLOW_LONGITUDINAL
  ca_finished <- f$finished & f$ca
  population <- f$population
  consented <- population & f$C %in% TRUE
  rt <- f$status %in% "RT"
  missing_iclv <- consented & f$iclv_in_data & !f$iclv_complete
  no_iclv_values <- consented & !f$iclv_in_data
  iclv_sample <- consented & f$iclv_in_data & f$iclv_complete
  not_applicable <- function(mask, columns) structure(mask, not_applicable = columns)

  # Short table. Rows 2 and 4 are first-timer rows; row 10 is the logits.
  rows <- list(
    R1 = ca_finished & (ft | lg),
    R2 = not_applicable(ft & ca_finished & f$exclusion %in% "OP PID", FLOW_LONGITUDINAL),
    R3 = ca_finished & (ft | lg) & f$exclusion %in% a3d_reasons,
    R4 = not_applicable(ft & ca_finished & (f$gc_blank | (f$gc5 & is.na(f$exclusion))), FLOW_LONGITUDINAL),
    R5 = population,
    R6 = population & (f$D1 %in% FALSE | f$D2 %in% TRUE),
    R7 = consented,
    R8 = consented & !rt,
    R9 = consented & rt,
    R10A = not_applicable(samples$A$used_rows, FLOW_LONGITUDINAL),
    R10B1 = not_applicable(samples$B1$used_rows, FLOW_LONGITUDINAL),
    R10B2 = not_applicable(samples$B2$used_rows, FLOW_LONGITUDINAL),
    R11a = consented,
    R11b = missing_iclv,
    R11c = no_iclv_values,
    R11 = iclv_sample
  )
  labels <- c(
    R1 = "Lived in California in 2021 and finished the survey (recruitment source known)",
    R2 = "- not shown the recontact question (OP panel PID; A3c)",
    R3 = "- answered 2023 under another ID (A3d rule)",
    R4 = "- other OP exclusions (gc = 5, blank gc; A3e, A3f)",
    R5 = "= Target respondents",
    R6 = "- no email given or opted out",
    R7 = "= Consented to recontact",
    R8 = "- did not start in 2023, or started but was not retained (C1, C3-C6)",
    R9 = "= Re-participated in 2023 (C7)",
    R10A = "Logit estimation sample, Model A",
    R10B1 = "Logit estimation sample, Model B1",
    R10B2 = "Logit estimation sample, Model B2",
    R11a = "ICLV: consented (row 7)",
    R11b = "- missing an ICLV model variable",
    R11c = "- no ICLV values in the current build",
    R11 = "= ICLV estimation sample (same rules for all columns)"
  )

  count_by <- function(mask, groups = c(FLOW_FIRST_TIME, FLOW_LONGITUDINAL), group = f$channel) {
    vapply(groups, function(g) sum(mask & group %in% g), numeric(1))
  }
  count_row <- function(mask) {
    n <- count_by(mask)
    out <- c(
      n[FLOW_FIRST_TIME],
      `First-time subtotal` = sum(n[FLOW_FIRST_TIME]),
      n[FLOW_LONGITUDINAL],
      Total = sum(n)
    )
    # Total stays the sum of the columns the row applies to.
    blank <- attr(mask, "not_applicable")
    if (length(blank)) {
      out[blank] <- NA
    }
    out
  }
  counts <- t(vapply(rows, count_row, numeric(7)))

  # Notes.
  n_of <- function(mask) sum(mask)
  by_column <- function(mask, groups = c(FLOW_FIRST_TIME, FLOW_LONGITUDINAL)) {
    n <- count_by(mask, groups)
    paste(sprintf("%s %d", names(n), n), collapse = ", ")
  }
  consent_unknown <- population & is.na(f$C)
  events <- function(mask) sprintf("re-participated (row 9 definition) %d; not %d", n_of(mask & rt), n_of(mask & !rt))
  logit_events <- function(model, label) {
    used <- samples[[model]]$used_rows
    event <- as.vector(as.logical(haven::zap_labels(database[[samples[[model]]$outcome]]))) %in% TRUE
    sprintf("%s: %d; not: %d.", label, n_of(used & event), n_of(used & !event))
  }
  so <- f$status %in% "SO"
  notes <- c(
    R1 = paste(
      "2021 home ZIP in California; finished the survey (first-timers: OP gc 1, 5 or blank, as in Table 1;",
      "longitudinal: Finished, gc not used); recruitment channel known. Equals Table 1 A1 - A2 - A3a - A3b",
      sprintf(
        "for first-timers. Longitudinal records whose recruitment source cannot be traced (%d) are left out.",
        n_of(ca_finished & f$channel %in% "L, source unknown")
      )
    ),
    R2 = paste(
      "Table 1 A3c. Not applied to longitudinal respondents: the 2021 longitudinal survey shows the opt-out",
      "item (EN02) to everyone and has no PID display logic."
    ),
    R3 = sprintf(
      paste(
        "Table 1 A3d for first-timers (2023 duplicate %d, email match %d). Longitudinal: the same rules (duplicate %d,",
        "email match %d) except the kept-side rule: the team's 2023 dedup keeps the earlier response and the",
        "longitudinal survey launched first, so a retained longitudinal response is the respondent's own."
      ),
      n_of(rows$R3 & ft & f$exclusion %in% "2023 duplicate"),
      n_of(rows$R3 & ft & f$exclusion %in% "2023 email match"),
      n_of(rows$R3 & lg & f$exclusion %in% "2023 duplicate"),
      n_of(rows$R3 & lg & f$exclusion %in% "2023 email match")
    ),
    R4 = sprintf(
      "Table 1 A3e (OP with a blank gc, %d) and A3f (OP recoded as gc = 5, %d).",
      n_of(rows$R4 & f$gc_blank), n_of(rows$R4 & f$gc5)
    ),
    R5 = "First-timers: Table 1 A4. Longitudinal: row 1 - row 3.",
    R6 = paste0(
      sprintf(
        "No email: %s. Opted out: %s.",
        by_column(population & f$D1 %in% FALSE), by_column(population & f$D2 %in% TRUE)
      ),
      " Longitudinal: the email item is the gift-card contact (shown when version = l) and EN02 is the opt-out box;",
      " the rule is that of convenience and mail-online (email given and not opted out).",
      if (n_of(consent_unknown)) {
        sprintf(" Consent unknown (email lookup not matched), in neither row 6 nor row 7: %s.", by_column(consent_unknown))
      } else {
        ""
      }
    ),
    R7 = "First-timers: Table 1 B3.",
    R8 = sprintf(
      paste(
        "Did not start (C1) %d; broke off (C3) %d; screened out (C4) %d; ineligible (C5) %d; status unresolved (C6) %d.",
        "Row 7 - row 9."
      ),
      n_of(consented & f$status %in% c("NR", "ND")), n_of(consented & f$status %in% "BO"),
      n_of(consented & so), n_of(consented & f$status %in% "IE"), n_of(consented & is.na(f$status))
    ),
    R9 = sprintf(
      paste(
        "In the team's retained 2023 file under their own 2021 ID (Table 1 C7; most submitted E2 with gc = 1,",
        "see the definitions sheet). Living outside California in 2023: %s."
      ),
      by_column(rows$R9 & f$ca_2023 %in% FALSE)
    ),
    R10A = paste("Table 1 D3.", logit_events("A", "Returned in 2023 (R_all = 1)")),
    R10B1 = paste("Table 1 D6 (convenience and mail-online only).", logit_events("B1", "Consented (C = 1)")),
    R10B2 = paste("Table 1 D9.", logit_events("B2", "Returned in 2023 (R = 1)")),
    R11a = "Row 7, all columns.",
    R11b = paste(
      "The ICLV rule (filter_data()): dropped when any iv_, dv_ or att_ variable is missing, as in the current",
      "build; not the logit rule of a missing category."
    ),
    R11c = "Consented under the rule here but refused under the ICLV's own rule, so the current build has no ICLV values.",
    R11 = paste0("Same steps for all columns. Outcome: ", events(iclv_sample), ".")
  )

  table <- as_tibble(counts, rownames = "row") %>%
    mutate(
      label = unname(labels[row]),
      notes = unname(coalesce(notes[row], "")),
      .after = row
    )

  # L-Non-OP split.
  l_non_op <- t(vapply(rows[c("R1", "R3", "R5", "R6", "R7", "R8", "R9", "R11b", "R11c", "R11")], function(mask) {
    c(count_by(mask & f$channel %in% "L-Non-OP", c("Paper", "Convenience"), f$l_source),
      `L-Non-OP` = sum(mask & f$channel %in% "L-Non-OP")
    )
  }, numeric(3)))
  l_non_op <- as_tibble(l_non_op, rownames = "row") %>%
    mutate(label = unname(labels[row]), .after = row)

  # Detail: the Table 1 rows for every column, plus the source-unknown records.
  detail_groups <- c(FLOW_FIRST_TIME, FLOW_LONGITUDINAL, "L, source unknown")
  in_scope <- f$channel %in% detail_groups
  not_started <- f$status %in% c("NR", "ND")
  named_reasons <- c("Early attention check", "Speeder")
  detail_rows <- list(
    A1 = in_scope,
    A2 = in_scope & f$finished & f$zip_status %in% "Outside CA",
    A3a = in_scope & !f$finished,
    A3b = in_scope & f$finished & f$zip_status %in% "Unknown",
    A3c = in_scope & ca_finished & ft & f$exclusion %in% "OP PID",
    A3d = in_scope & ca_finished & f$exclusion %in% a3d_reasons,
    A3e = in_scope & ca_finished & ft & f$gc_blank,
    A3f = in_scope & ca_finished & ft & f$gc5 & is.na(f$exclusion),
    `A3 source unknown` = ca_finished & f$channel %in% "L, source unknown" &
      !f$exclusion %in% a3d_reasons,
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
  detail <- t(vapply(detail_rows, function(mask) {
    n <- count_by(mask, detail_groups)
    c(n, Total = sum(n))
  }, numeric(length(detail_groups) + 1)))
  detail <- as_tibble(detail, rownames = "row")

  # Column arithmetic of the short table (0 = holds).
  value <- function(r) {
    x <- counts[r, ]
    x[is.na(x)] <- 0
    x
  }
  checks <- rbind(
    `R1 - R2 - R3 - R4 - R5` = value("R1") - value("R2") - value("R3") - value("R4") - value("R5"),
    `R5 - R6 - R7 - consent unknown` = value("R5") - value("R6") - value("R7") -
      count_row(consent_unknown),
    `R7 - R8 - R9` = value("R7") - value("R8") - value("R9"),
    `R11a - R11b - R11c - R11` = value("R11a") - value("R11b") - value("R11c") - value("R11")
  )
  checks <- as_tibble(checks, rownames = "check")

  # First-timer columns against Table 1.
  t1 <- status_table$table
  t1_value <- function(r) unlist(t1[t1$row == r, FLOW_FIRST_TIME])
  t1_rows <- list(
    R1 = t1_value("A1") - t1_value("A2") - t1_value("A3a") - t1_value("A3b"),
    R2 = t1_value("A3c"),
    R3 = t1_value("A3d"),
    R4 = t1_value("A3e") + t1_value("A3f"),
    R5 = t1_value("A4"),
    R6 = t1_value("B1") + t1_value("B2"),
    R7 = t1_value("B3"),
    R8 = t1_value("B3") - t1_value("C7"),
    R9 = t1_value("C7"),
    R10A = t1_value("D3"),
    R10B1 = t1_value("D6"),
    R10B2 = t1_value("D9")
  )
  comparison <- t(vapply(names(t1_rows), function(r) {
    counts[r, FLOW_FIRST_TIME] - t1_rows[[r]]
  }, numeric(3)))
  comparison <- as_tibble(comparison, rownames = "row")
  if (any(as.matrix(comparison[FLOW_FIRST_TIME]) != 0)) {
    print(comparison)
    stop("The first-timer columns differ from Table 1.", call. = FALSE)
  }
  if (any(as.matrix(checks[-1]) != 0)) {
    print(checks)
    stop("The column arithmetic of the flow table does not hold.", call. = FALSE)
  }

  list(
    table = table,
    l_non_op = l_non_op,
    detail = detail,
    checks = checks,
    table1_comparison = comparison
  )
}
