# Reconciles the ICLV numbers of the chapter's Table 3.1 (the build of
# 2026-11-24/26: 5,309 after the source filter, 3,783 after refusals,
# 3,267 in the estimation sample, 1,233 participated) with rows 7, 9 and 11
# of the flow table, respondent by respondent. `chapter` has one row per
# 2021 record with meta_response_id, dv_retention (0/1, missing when not in
# the ICLV data) and eligible_iclv of that build.
#
# For each stage it gives the records lost (in the chapter, not in the new
# row) and gained, by reason and column; the first reason that applies:
#   OP gc = 5 or blank gc  - no longer pass the 2021 screen (flow row 4)
#   A3c / A3d              - flow rows 2 and 3
#   outside row 1          - residence, finishing or recruitment source
#   consent rule           - the flow table's consent (row 6) differs from the
#                            ICLV's refusal rule
#   ICLV missing           - missing an ICLV variable in one build only
#   outcome definition     - in the retained 2023 file (row 9) vs the
#                            ICLV outcome of the chapter build
# Also compares the 2023 outcome of row 9 with the outcome of the current
# ICLV build among the consented.
reconcile_iclv_sample <- function(flow, chapter) {
  if (!identical(flow$meta_response_id, as.character(chapter$meta_response_id))) {
    stop("The chapter build does not line up with the flow panel.", call. = FALSE)
  }
  f <- flow
  groups <- c(FLOW_FIRST_TIME, FLOW_LONGITUDINAL, "L, source unknown")
  a3d_reasons <- c("2023 duplicate", "2023 email match")
  old_dv <- as.numeric(haven::zap_labels(chapter$dv_retention))
  old_target <- !is.na(old_dv)
  old_sample <- as.logical(haven::zap_labels(chapter$eligible_iclv)) %in% TRUE
  old_participated <- old_dv %in% 1
  old_stage2 <- f$finished & f$ca & f$channel %in% c(FLOW_FIRST_TIME, FLOW_LONGITUDINAL)

  rt <- f$status %in% "RT"
  new_target <- f$population & f$C %in% TRUE
  new_sample <- new_target & f$iclv_in_data & f$iclv_complete
  new_participated <- new_target & rt

  row1 <- f$finished & f$ca & f$channel %in% c(FLOW_FIRST_TIME, FLOW_LONGITUDINAL)
  base_reason <- case_when(
    f$first_time & (f$gc5 | f$gc_blank) ~ "OP gc = 5 or blank gc (row 4)",
    f$exclusion %in% "OP PID" ~ "OP panel PID (row 2, A3c)",
    f$first_time & f$exclusion %in% a3d_reasons ~ "A3d, first-timers (row 3)",
    !f$first_time & f$exclusion %in% a3d_reasons ~ "A3d, longitudinal (row 3)",
    !row1 ~ "Outside row 1 (residence, finishing or source)",
    !(f$C %in% TRUE) ~ "Consent rule: not consented under row 6, not refused under the ICLV rule",
    TRUE ~ NA_character_
  )
  gained_target_reason <- case_when(
    !old_stage2 ~ "Outside the chapter's 5,309",
    TRUE ~ "Consent rule: consented under row 6, refused under the ICLV rule"
  )

  stage_reasons <- function(old, new, lost_other, gained_other) {
    lost <- old & !new
    gained <- new & !old
    bind_rows(
      tibble(direction = "lost", reason = coalesce(base_reason, lost_other)[lost], channel = f$channel[lost]),
      tibble(direction = "gained", reason = gained_other[gained], channel = f$channel[gained])
    )
  }
  lost_sample_other <- case_when(
    !f$iclv_in_data ~ "No ICLV values in the current build",
    !f$iclv_complete ~ "ICLV missing: missing in the current build only",
    TRUE ~ "Other"
  )
  gained_sample <- if_else(old_target, "ICLV missing: missing in the chapter build only", gained_target_reason)
  lost_part_other <- if_else(new_target & !rt, "Outcome definition: ICLV participated, not in row 9", "Other")
  gained_part <- if_else(old_target, "Outcome definition: in row 9, ICLV not participated", gained_target_reason)

  reasons <- bind_rows(
    stage_reasons(old_target, new_target, "Other", gained_target_reason) %>%
      mutate(stage = "Target / consented (chapter 3,783 vs row 7)"),
    stage_reasons(old_participated, new_participated, lost_part_other, gained_part) %>%
      mutate(stage = "Participated in 2023 (chapter 1,233 vs row 9)"),
    stage_reasons(old_sample, new_sample, lost_sample_other, gained_sample) %>%
      mutate(stage = "ICLV estimation sample (chapter 3,267 vs row 11)")
  ) %>%
    mutate(channel = factor(channel, levels = groups)) %>%
    count(stage, direction, reason, channel, .drop = FALSE) %>%
    filter(!is.na(reason)) %>%
    pivot_wider(names_from = channel, values_from = n, values_fill = 0) %>%
    group_by(stage, direction, reason) %>%
    filter(sum(c_across(all_of(groups))) > 0) %>%
    ungroup() %>%
    mutate(Total = rowSums(across(all_of(groups)))) %>%
    arrange(
      match(stage, c(
        "Target / consented (chapter 3,783 vs row 7)",
        "Participated in 2023 (chapter 1,233 vs row 9)",
        "ICLV estimation sample (chapter 3,267 vs row 11)"
      )),
      desc(direction), reason
    )

  count_groups <- function(mask) {
    n <- vapply(groups, function(g) sum(mask & f$channel %in% g), numeric(1))
    c(n, Total = sum(n))
  }
  totals <- rbind(
    `Chapter: after source filter (5,309)` = count_groups(old_stage2),
    `Chapter: target, not refused (3,783)` = count_groups(old_target),
    `Chapter: participated (1,233)` = count_groups(old_participated),
    `Chapter: estimation sample (3,267)` = count_groups(old_sample),
    `New: row 7, consented` = count_groups(new_target),
    `New: row 9, re-participated` = count_groups(new_participated),
    `New: row 11, ICLV estimation sample` = count_groups(new_sample)
  )
  totals <- as_tibble(totals, rownames = "count")

  # Row 9 against the outcome of the current ICLV build, among the consented.
  outcome_class <- case_when(
    !new_target ~ NA_character_,
    !f$iclv_in_data ~ "No ICLV values in the current build",
    rt & f$iclv_outcome %in% 1 ~ "Row 9 yes, ICLV outcome 1",
    rt & f$iclv_outcome %in% 0 ~ "Row 9 yes, ICLV outcome 0",
    !rt & f$iclv_outcome %in% 1 ~ "Row 9 no, ICLV outcome 1",
    !rt & f$iclv_outcome %in% 0 ~ "Row 9 no, ICLV outcome 0"
  )
  outcome_detail <- case_when(
    outcome_class %in% c("Row 9 yes, ICLV outcome 0", "Row 9 no, ICLV outcome 1") &
      is.na(f$status) ~ paste0(" (status unresolved, C6: ", coalesce(f$issue, "none"), ")"),
    outcome_class %in% c("Row 9 yes, ICLV outcome 0", "Row 9 no, ICLV outcome 1") ~
      paste0(" (status ", f$status, ")"),
    TRUE ~ ""
  )
  outcomes <- tibble(class = paste0(outcome_class, outcome_detail), channel = factor(f$channel, levels = groups)) %>%
    filter(!is.na(outcome_class)) %>%
    count(class, channel, .drop = FALSE) %>%
    pivot_wider(names_from = channel, values_from = n, values_fill = 0) %>%
    mutate(Total = rowSums(across(all_of(groups)))) %>%
    select(-`L, source unknown`)

  list(totals = totals, reasons = reasons, outcomes = outcomes)
}
