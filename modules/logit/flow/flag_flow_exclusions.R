# Exclusions for the Chapter 3 flow table (the replacement of Table 3.1):
# the rules of flag_logit_exclusions() applied to first-time and
# longitudinal respondents alike. Copied from flag_logit_exclusions() rather
# than shared, so that the committee's Table 1 code stays as it was.
#
#   "OP PID"           (A3c) OP first-timers with a panel PID. Not applied to
#                      longitudinal respondents: the 2021 longitudinal survey
#                      has no PID display logic.
#   "2023 duplicate"   (A3d) Answered 2023 under another ID, found by the team's
#                      dedup: their complete 2023 response was dropped from the
#                      retained file as a duplicate 2023 email, or (first-timers
#                      only) they are retained and a dropped complete at the
#                      same invitation address has another ID. The team's dedup
#                      keeps the earlier response, and the longitudinal survey
#                      launched first, so a retained longitudinal response is
#                      the respondent's own; the kept-side rule is therefore
#                      not applied to longitudinal respondents (user decision,
#                      2026-12-01). It stays for first-timers so that their
#                      counts equal the committee's Table 1.
#   "2023 email match" (A3d) Not retained, and their 2021 email equals the
#                      invitation or typed email of a 2023 complete under
#                      another ID.
#
# The base is every California record that passes the 2021 screen in a
# first-time channel or the longitudinal survey. `email_2021` holds the 2021
# emails of both (load_logit_email_2021()$text and
# load_longitudinal_email_2021()$text). Emails are lower case with all
# whitespace removed. Only the reason is returned; no email leaves this
# function.
flag_flow_exclusions <- function(panel, retained, raw, email_2021) {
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

  longitudinal <- as.character(panel$meta_distribution_channel) %in% "longitudinal"
  base <- panel$passes_2021_screen %in% TRUE &
    panel$is_ca %in% TRUE &
    (panel$logit_first_time %in% TRUE | longitudinal)
  op <- as.character(convert_labelled_to_factor(panel$logit_channel)) %in% "OP"
  pid_filled <- !is.na(trim_id(panel$PID))
  retained_2023 <- panel$retained_2023 %in% TRUE
  dropped_duplicate <- !retained_2023 &
    panel$raw_reached_2023 %in% TRUE &
    panel$gc_pass_2023 %in% TRUE
  kept_side <- retained_2023 &
    people$uid %in% kept_with_other_dropped &
    panel$logit_first_time %in% TRUE
  email_match <- !retained_2023 & people$ResponseId %in% matched_ids

  reason <- case_when(
    op & pid_filled ~ "OP PID",
    dropped_duplicate | kept_side ~ "2023 duplicate",
    email_match ~ "2023 email match"
  )
  panel$flow_exclusion <- if_else(base, reason, NA_character_)
  counts <- table(panel$flow_exclusion[longitudinal])
  message(
    "Flow exclusions among longitudinal respondents (A3d rule): ",
    paste(sprintf("%s %d", names(counts), as.integer(counts)), collapse = "; ")
  )
  panel
}
