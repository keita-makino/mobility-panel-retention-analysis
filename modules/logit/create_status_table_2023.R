# Status table for the committee's 2026-11-25 template (Table 1 of the
# deliverable): rows A1-C7a and D1-D9 by 2021 channel, the K1-K7 identities
# and a note per row. The population is first-time respondents who lived in
# California in 2021 and passed the 2021 screen, minus the A3c/A3d exclusions
# (`logit_exclusion`). Finished OP records with gc = 5 or a blank gc fail the
# screen; those that would otherwise be in the population get their own rows
# (A3e, A3f), after A3c and A3d, so that A1 - A2 - A3a - A3b is every
# finished California first-timer and A3c-A3f follow the order of the
# counts agreed on 2026-11-26. D1-D9 carry A4 to the estimation samples of
# Models A, B1 and B2 (`samples`, from get_logit_estimation_sample()).
# Rows A3c-A3f, D and D1-D9 and K5-K7 are not in the 2026-11-25 template;
# the copy that write_status_table_2023() fills needs them labelled in
# column A (modules/logit/status_table.R).
#
# Usage:
#   result <- create_status_table_2023(database, samples)
#   write_status_table_2023(result, template_path, output_path)

# Chapter figures (Table 3.1, as summarized in the committee instructions §3.1).
get_status_table_chapter_figures <- function() {
  figures <- rbind(
    A4 = c(3071, 190, 855, 4116),
    `B1 + B2` = c(1320, 34, 129, 1483),
    B3 = c(1751, 156, 726, 2633),
    C7 = c(300, 37, 193, 530)
  )
  colnames(figures) <- c(names(LOGIT_CHANNELS), "Total")
  figures
}

create_status_table_2023 <- function(
  database,
  samples,
  chapter_figures = get_status_table_chapter_figures()
) {
  sample_models <- c("A", "B1", "B2")
  if (!all(sample_models %in% names(samples))) {
    stop("samples needs the estimation samples of Models A, B1 and B2.", call. = FALSE)
  }
  # A saved database stores flags as numbers and blank strings for missing text.
  as_flag <- function(x) as.logical(haven::zap_labels(x))
  as_text <- function(x) {
    x <- as.character(haven::zap_labels(haven::zap_missing(x)))
    x[x %in% ""] <- NA_character_
    x
  }

  d <- tibble(
    channel = as.character(convert_labelled_to_factor(database$logit_channel)),
    first_time = as_flag(database$logit_first_time) %in% TRUE,
    zip_status = as_text(database$zip_status_2021),
    passes = as_flag(database$passes_2021_screen) %in% TRUE,
    gc5 = as_flag(database$logit_gc5_2021) %in% TRUE,
    gc_blank = as_flag(database$logit_gc_blank_2021) %in% TRUE,
    eligible = as_flag(database$eligible_logit) %in% TRUE,
    eligible_s5 = as_flag(database$eligible_logit_s5) %in% TRUE,
    exclusion = as_text(database$logit_exclusion),
    exclusion_s5 = as_text(database$logit_exclusion_s5),
    D1 = as_flag(database$D1),
    D2 = as_flag(database$D2),
    C = as_flag(database$C),
    status = as_text(database$status_2023),
    issue = as_text(database$status_2023_issue),
    reason = as_text(database$screening_reason_2023),
    ca_2023 = as_flag(database$is_ca_2023),
    raw_matched = as_flag(database$raw_matched_2023),
    raw_reached = as_flag(database$raw_reached_2023),
    gc_pass = as_flag(database$gc_pass_2023)
  )
  # Estimation samples and their events, as row masks of the database.
  for (model in sample_models) {
    s <- samples[[model]]
    event <- as.vector(as.logical(haven::zap_labels(database[[s$outcome]]))) %in% TRUE
    d[[paste0(model, "_eligible")]] <- s$eligible_rows
    d[[paste0(model, "_used")]] <- s$used_rows
    d[[paste0(model, "_event")]] <- s$used_rows & event
  }
  d <- d %>% filter(first_time)

  if (any(!d$channel %in% names(LOGIT_CHANNELS))) {
    stop("Unexpected first-time channel in the database.", call. = FALSE)
  }
  if (any(!d$zip_status %in% c("CA", "Outside CA", "Unknown"))) {
    stop(
      "zip_status_2021 is missing or has unexpected values. Rebuild the database.",
      call. = FALSE
    )
  }

  ca_screened <- d$zip_status == "CA" & d$passes
  a3d_reasons <- c("2023 duplicate", "2023 email match")
  if (any(!is.na(d$exclusion) & !(d$exclusion %in% c("OP PID", a3d_reasons) & ca_screened))) {
    stop(
      "logit_exclusion is set outside California screened first-timers or has an unexpected value.",
      call. = FALSE
    )
  }
  population <- ca_screened & is.na(d$exclusion)
  # The finished OP records with gc = 5 or a blank gc fail the 2021 screen.
  # A1 - A2 - A3a - A3b counts them in; A3c and A3d take their exclusion
  # reason (the reasons of `logit_exclusion_s5` cover gc = 5 and equal
  # `logit_exclusion` on the screened records); A3e and A3f take the rest.
  if (any(d$gc5 & d$passes) || any(d$gc_blank & d$passes) || any(d$gc5 & d$gc_blank)) {
    stop("gc = 5, blank gc and the 2021 screen overlap. Rebuild the database.", call. = FALSE)
  }
  if (!identical(d$exclusion[d$passes], d$exclusion_s5[d$passes]) ||
    any(!is.na(d$exclusion_s5) & !(d$passes | d$gc5))) {
    stop("logit_exclusion_s5 does not extend logit_exclusion. Rebuild the database.", call. = FALSE)
  }
  finished <- d$passes | d$gc5 | d$gc_blank
  ca_finished <- d$zip_status == "CA" & finished
  reason <- d$exclusion_s5
  gc5_population <- d$gc5 & d$eligible_s5 & !d$eligible
  # Each estimation sample lies within the population (B2: consenters).
  for (model in sample_models) {
    eligible <- d[[paste0(model, "_eligible")]]
    if (any(eligible & !population) || any(d[[paste0(model, "_used")]] & !eligible)) {
      stop("The Model ", model, " sample is not within the population.", call. = FALSE)
    }
  }
  consented <- population & d$C %in% TRUE
  known_2023 <- c("ND", "NR", "BO", "SO", "IE", "RT")
  if (any(consented & !is.na(d$status) & !d$status %in% known_2023)) {
    stop("Unexpected 2023 status among consenters.", call. = FALSE)
  }
  not_started <- d$status %in% c("NR", "ND")
  so <- d$status %in% "SO"
  named_reasons <- c("Early attention check", "Speeder")

  # A3a (not finished) is applied first, so A2 and A3b cover finished
  # respondents only and A1 - A3a is the finished first-time total.
  rows <- list(
    A1 = rep(TRUE, nrow(d)),
    A2 = finished & d$zip_status == "Outside CA",
    A3a = !finished,
    A3b = finished & d$zip_status == "Unknown",
    A3c = ca_finished & reason %in% "OP PID",
    A3d = ca_finished & reason %in% a3d_reasons,
    A3e = ca_finished & d$gc_blank,
    A3f = ca_finished & d$gc5 & is.na(reason),
    A4 = population,
    B1 = population & d$D1 %in% FALSE,
    B2 = population & d$D2 %in% TRUE,
    B3 = consented,
    C1 = consented & not_started,
    C2 = consented & !not_started,
    C3 = consented & d$status %in% "BO",
    C4a = consented & so & d$reason %in% "Early attention check",
    C4b = consented & so & d$reason %in% "Speeder",
    C4c = consented & so & !d$reason %in% named_reasons,
    C5 = consented & d$status %in% "IE",
    C6 = consented & is.na(d$status),
    C7 = consented & d$status %in% "RT",
    C7a = consented & d$status %in% "RT" & d$ca_2023 %in% FALSE,
    D1 = d$A_eligible,
    D2 = d$A_eligible & !d$A_used,
    D3 = d$A_used,
    D4 = d$B1_eligible,
    D5 = d$B1_eligible & !d$B1_used,
    D6 = d$B1_used,
    D7 = d$B2_eligible,
    D8 = d$B2_eligible & !d$B2_used,
    D9 = d$B2_used
  )
  if (!identical(rows$A3f, gc5_population)) {
    stop("A3f differs from the gc = 5 records of the S5 population.", call. = FALSE)
  }
  if (!identical(rows$D1, population) || !identical(rows$D7, consented)) {
    stop("The Model A and B2 samples do not start from A4 and B3.", call. = FALSE)
  }

  count_row <- function(mask) {
    n <- vapply(names(LOGIT_CHANNELS), function(ch) sum(mask & d$channel == ch), numeric(1))
    c(n, Total = sum(n))
  }
  counts <- t(vapply(rows, count_row, numeric(length(names(LOGIT_CHANNELS)) + 1)))
  value <- function(r) counts[r, ]

  checks <- rbind(
    K1 = value("A1") - value("A2") - value("A3a") - value("A3b") - value("A3c") -
      value("A3d") - value("A3e") - value("A3f") - value("A4"),
    K2 = value("A4") - value("B1") - value("B2") - value("B3"),
    K3 = value("B3") - value("C1") - value("C2"),
    K4 = value("C2") - value("C3") - value("C4a") - value("C4b") - value("C4c") -
      value("C5") - value("C6") - value("C7"),
    K5 = value("D1") - value("D2") - value("D3"),
    K6 = value("D4") - value("D5") - value("D6"),
    K7 = value("D7") - value("D8") - value("D9")
  )

  ours <- rbind(
    A4 = value("A4"),
    `B1 + B2` = value("B1") + value("B2"),
    B3 = value("B3"),
    C7 = value("C7")
  )

  # Notes give totals; the per-row counts are in the table.
  issue_summary <- function(mask) {
    tab <- table(d$issue[mask])
    if (!length(tab)) {
      return("")
    }
    paste(sprintf("%s %d", names(tab), as.integer(tab)), collapse = "; ")
  }
  reason_summary <- function(mask) {
    tab <- table(coalesce(d$reason[mask], "reason differs across tied attempts"))
    paste(sprintf("%s %d", names(tab), as.integer(tab)), collapse = "; ")
  }
  duplicate_note <- if (any(rows$C4c & d$reason %in% "Duplicate 2023 email")) {
    " Duplicate 2023 email = a complete response (E2 submitted, gc = 1) dropped from the team's 2023 file as a duplicate."
  } else {
    ""
  }
  n_of <- function(mask) sum(mask)
  nonconsenter_record <- population & d$issue %in% "nonconsenter_in_export"
  consent_unknown <- population & is.na(d$C)
  rt_mismatch <- rows$C7 & d$issue %in% "retained_export_mismatch"
  rt_gc_blank <- rt_mismatch & d$raw_matched %in% TRUE & d$raw_reached %in% TRUE & is.na(d$gc_pass)
  rt_other_mismatch <- rt_mismatch & !rt_gc_blank
  by_channel <- function(mask) {
    n <- vapply(names(LOGIT_CHANNELS), function(ch) sum(mask & d$channel == ch), numeric(1))
    paste(sprintf("%s %d", names(n)[n > 0], n[n > 0]), collapse = ", ")
  }
  rt_residence_unknown <- rows$C7 & is.na(d$ca_2023)
  nonconsenter_note <- function(mask) {
    n <- n_of(mask & nonconsenter_record)
    if (n) sprintf("Includes %d with a 2023 record despite no 2021 consent.", n) else ""
  }

  gc5_note <- function(mask) {
    n <- n_of(mask & d$gc5)
    if (n) sprintf(" Includes %d OP records with gc = 5 (see A3f).", n) else ""
  }
  sample_note <- function(model, outcome_label) {
    used <- d[[paste0(model, "_used")]]
    events <- n_of(d[[paste0(model, "_event")]])
    sprintf("%s: %d; not: %d.", outcome_label, events, n_of(used) - events)
  }
  dropped_variables <- function(model) {
    rule <- samples[[model]]$missing_rule
    variables <- rule$variable[rule$treatment == "drop (under threshold)"]
    labels <- vapply(variables, function(variable) {
      definition <- get_variable_definitions_by_names(variable)
      if (length(definition)) definition[[1]]$label else variable
    }, character(1))
    paste(labels, collapse = ", ")
  }
  dropped_note <- sprintf(
    paste(
      "Dropped because a predictor is missing, for the predictors missing for under 1%% of the",
      "population (a 'missing' category is kept for the others): %s."
    ),
    dropped_variables("A")
  )

  notes <- c(
    A1 = sprintf(
      paste(
        "All 2021 first-time records in the three channels, before any filter.",
        "A1 - A3a = %d finished the survey (OP: gc 1, 5 or blank); A1 - A2 - A3a - A3b = %d",
        "of them lived in California."
      ),
      value("A1")[["Total"]] - value("A3a")[["Total"]],
      value("A1")[["Total"]] - value("A2")[["Total"]] - value("A3a")[["Total"]] -
        value("A3b")[["Total"]]
    ),
    A2 = "Finished (OP: gc 1, 5 or blank); 2021 home ZIP is a valid US ZIP outside California.",
    A3a = paste(
      "Response not finished (the email and recontact items are at the end of the survey),",
      "or an OP record whose gc is not 1, 5 or blank. Applied first, so it covers every location."
    ),
    A3b = "Finished (OP: gc 1, 5 or blank); 2021 home ZIP missing, malformed or not a US ZIP (residence unknown).",
    A3c = paste0(
      paste(
        "California, finished; OP respondent with a panel PID. The survey did not show them",
        "the recontact email question, so they were never offered recontact."
      ),
      gc5_note(rows$A3c)
    ),
    A3d = paste0(
      sprintf(
        paste(
          "California, finished; answered 2023 under another ID, so their own record is not a dropout.",
          "%d via the team's 2023 dedup: their complete 2023 response (E2 submitted, gc = 1 or blank) was dropped",
          "from the team's file as a duplicate 2023 email, or they were retained while a dropped complete at the",
          "same invitation address has another ID. %d not retained whose 2021 email (lower case, spaces removed)",
          "equals the invitation or typed email of a 2023 complete under another ID."
        ),
        n_of(rows$A3d & reason %in% "2023 duplicate"),
        n_of(rows$A3d & reason %in% "2023 email match")
      ),
      gc5_note(rows$A3d)
    ),
    # The PID sentence rests on a count the user made by hand on 2026-11-30
    # (the database has no PID column).
    A3e = sprintf(
      paste(
        "California, finished OP record with a blank gc: stopped by a quota part-way, before the",
        "recontact email question (gc is set only at the end of the survey). One of them also has a",
        "panel PID (counted by hand on 2026-11-30); the counts of 2026-11-26 put it with the PID",
        "respondents (%d = A3c + 1), so they had %d here."
      ),
      n_of(rows$A3c) + 1L, n_of(rows$A3e) - 1L
    ),
    # The first sentence is the committee's wording (2026-11-27).
    A3f = sprintf(
      paste(
        "%d OP responses that Qualtrics recoded as gc = 5 after fielding. No document defines the code,",
        "but the evidence (emails and IP addresses shared with other 2021 responses) indicates that",
        "most are repeat responses. California, finished, not in A3c or A3d (sensitivity S5 puts them back).",
        "Of the %d finished OP records with gc = 5 at any location, the others are in A2, A3b, A3c and A3d."
      ),
      n_of(rows$A3f), n_of(d$gc5)
    ),
    D1 = "All of A4.",
    D2 = dropped_note,
    D3 = sample_note("A", "Returned in 2023 (R_all = 1)"),
    D4 = "A4 in the convenience and mail-online channels (OP had no consent decision).",
    D5 = dropped_note,
    D6 = sample_note("B1", "Consented (C = 1)"),
    D7 = "Consented (C = 1): all of B3.",
    D8 = dropped_note,
    D9 = sample_note("B2", "Returned in 2023 (R = 1)"),
    B1 = nonconsenter_note(rows$B1),
    B2 = nonconsenter_note(rows$B2),
    B3 = if (n_of(consent_unknown)) {
      sprintf(
        "Consent unknown for %d (2021 email lookup not matched); they are in no B row.",
        n_of(consent_unknown)
      )
    } else {
      ""
    },
    C1 = "Includes any bounced invitations (no bounce records are available).",
    C2 = if (n_of(rows$C6)) "B3 - C1; includes the C6 cases." else "B3 - C1.",
    C4a = "Failed an early attention check (A_i or A_aa); this sets gc = 2 and ends the survey.",
    C4b = "gc = 4 (total duration under 735 s ends the survey); takes precedence over C4a when both apply.",
    C4c = if (n_of(rows$C4c)) {
      paste0("By reason: ", reason_summary(rows$C4c), ".", duplicate_note)
    } else {
      "None identified; gc failures without an identified reason are in C6."
    },
    C5 = "No eligibility screen was applied in 2023.",
    C6 = if (n_of(rows$C6)) paste("By issue:", issue_summary(rows$C6)) else "None.",
    # These records also have a blank gc in the retained file,
    # and every blank-gc record there is unfinished (Finished = 0, no final page).
    C7 = if (n_of(rt_mismatch)) {
      paste(c(
        if (n_of(rt_gc_blank)) {
          sprintf(
            paste(
              "Includes %d (%s) who submitted E2 but broke off before the end of the survey (Finished = 0);",
              "gc is set only at the end, so it is blank in both the raw export and the team's file.",
              "The team's file keeps them, so they are counted as RT."
            ),
            n_of(rt_gc_blank), by_channel(rt_gc_blank)
          )
        },
        if (n_of(rt_other_mismatch)) {
          sprintf(
            "Includes %d whose raw-export record does not otherwise confirm retention.",
            n_of(rt_other_mismatch)
          )
        }
      ), collapse = " ")
    } else {
      ""
    },
    C7a = sprintf(
      "From 2023 home_state (geocoded home location). Unknown (blank or unrecognized) for %d.",
      n_of(rt_residence_unknown)
    )
  )

  table <- as_tibble(counts, rownames = "row") %>%
    mutate(notes = unname(coalesce(notes[row], "")))

  issues <- d %>%
    filter(population, !is.na(issue)) %>%
    count(issue, channel) %>%
    pivot_wider(names_from = channel, values_from = n, values_fill = 0)

  list(
    table = table,
    checks = as_tibble(checks, rownames = "check"),
    comparison = as_tibble(
      ours - chapter_figures[rownames(ours), , drop = FALSE],
      rownames = "compare"
    ),
    issues = issues
  )
}
