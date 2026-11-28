# Exclusions from the Chapter 3 logit population (status-table rows A3c and
# A3d). They apply to California first-timers who pass the 2021 screen, in
# this order, one reason per respondent:
#
#   "OP PID"           (A3c) OP respondents with a panel PID. The survey did not
#                      show them the recontact email question.
#   "2023 duplicate"   (A3d) Answered 2023 under another ID, found by the team's
#                      dedup: their complete 2023 response was dropped from the
#                      retained file as a duplicate 2023 email, or they are
#                      retained and a dropped complete at the same invitation
#                      address has another ID.
#   "2023 email match" (A3d) Not retained, and their 2021 email equals the
#                      invitation or typed email of a 2023 complete under
#                      another ID.
#
# `logit_exclusion_s5` gives the same reasons for sensitivity S5, whose base
# also takes the finished OP records with gc = 5 (`logit_gc5_2021`).
#
# Emails are lower case with all whitespace removed. A 2023 complete submitted
# page E2 with gc = 1 or blank (as in recode_status_2023_flags()). Uses the
# link flags from join_status_2023(), not status_2023, so it can run before
# eligibility is set. Only the reason is returned; no email leaves this function.
flag_logit_exclusions <- function(panel, retained, raw, email_2021) {
  trim_id <- function(x) {
    x <- trimws(as.character(x))
    x[!nzchar(x)] <- NA_character_
    x
  }

  completes <- raw %>%
    recode_status_2023_flags() %>%
    filter(reached_2023, gc_pass_2023 %in% TRUE | is.na(gc_pass_2023)) %>%
    transmute(
      reference = trim_id(ExternalReference),
      kept = as.character(ResponseId) %in% as.character(retained$ResponseId),
      invitation = normalize_email(RecipientEmail),
      typed = normalize_email(EN1_4)
    )

  # Invitation addresses holding both a kept and a dropped complete: the kept
  # record's ID, when a dropped complete there has another (or no) ID.
  shared <- completes %>%
    filter(!is.na(invitation)) %>%
    group_by(invitation) %>%
    filter(any(kept), any(!kept)) %>%
    ungroup()
  kept_with_other_dropped <- shared %>%
    filter(kept, !is.na(reference)) %>%
    select(invitation, reference) %>%
    inner_join(
      shared %>% filter(!kept) %>% select(invitation, dropped_reference = reference),
      by = "invitation", relationship = "many-to-many"
    ) %>%
    filter(is.na(dropped_reference) | dropped_reference != reference) %>%
    distinct(reference) %>%
    pull(reference)

  # 2021 responses whose email appears on a 2023 complete under another ID.
  complete_emails <- completes %>%
    select(reference, invitation, typed) %>%
    pivot_longer(c(invitation, typed), values_to = "email") %>%
    filter(!is.na(email)) %>%
    distinct(reference, email)
  people <- tibble(
    ResponseId = as.character(panel$meta_response_id),
    uid = trim_id(panel$UID)
  )
  matched_ids <- people %>%
    inner_join(email_2021 %>% distinct(ResponseId, email),
      by = "ResponseId",
      relationship = "many-to-many"
    ) %>%
    inner_join(complete_emails, by = "email", relationship = "many-to-many") %>%
    filter(is.na(reference) | is.na(uid) | reference != uid) %>%
    distinct(ResponseId) %>%
    pull(ResponseId)

  # The reasons are row by row, so they are set once on the S5 base (the 2021
  # screen plus the gc = 5 records) and masked to the main base.
  base <- get_logit_eligibility(
    panel$passes_2021_screen,
    panel$logit_first_time,
    panel$is_ca
  ) %in% TRUE
  base_s5 <- get_logit_eligibility(
    panel$passes_2021_screen | panel$logit_gc5_2021,
    panel$logit_first_time,
    panel$is_ca
  ) %in% TRUE
  op <- as.character(convert_labelled_to_factor(panel$logit_channel)) %in% "OP"
  pid_filled <- !is.na(trim_id(panel$PID))
  retained_2023 <- panel$retained_2023 %in% TRUE
  dropped_duplicate <- !retained_2023 &
    panel$raw_reached_2023 %in% TRUE &
    panel$gc_pass_2023 %in% TRUE
  kept_side <- retained_2023 & people$uid %in% kept_with_other_dropped
  email_match <- !retained_2023 & people$ResponseId %in% matched_ids

  reason <- case_when(
    op & pid_filled ~ "OP PID",
    dropped_duplicate | kept_side ~ "2023 duplicate",
    email_match ~ "2023 email match"
  )
  panel$logit_exclusion <- if_else(base, reason, NA_character_)
  panel$logit_exclusion_s5 <- if_else(base_s5, reason, NA_character_)
  counts <- table(panel$logit_exclusion)
  message(
    "Logit exclusions (A3c/A3d): ",
    paste(sprintf("%s %d", names(counts), as.integer(counts)), collapse = "; ")
  )
  counts_s5 <- table(panel$logit_exclusion_s5[base_s5 & !base])
  message(
    "S5 exclusions among the gc = 5 records: ",
    paste(sprintf("%s %d", names(counts_s5), as.integer(counts_s5)), collapse = "; ")
  )
  panel
}
