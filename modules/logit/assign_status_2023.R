assign_status_2023 <- function(panel) {
  logit_require_columns(
    panel,
    c(
      "eligible_logit", "D1", "D2", "C", "D3", "D4", "retained_2023",
      "raw_matched_2023", "started_2023", "raw_reached_2023", "gc_pass_2023",
      "ineligible_2023", "screened_out_2023", "screening_reason_2023", "attempt_conflict_2023"
    )
  )

  df_status <- panel %>%
    mutate(
      # D1 is NA when the 2021 email lookup could not be matched.
      email_not_provided = !D1,
      opted_out_of_contact = D2,
      invitation_not_delivered = D3 %in% FALSE | D4 %in% TRUE,

      # Compare the exports only when consent and the required link are known.
      can_check_exports = !is.na(D1) & !is.na(C) & (!C | !is.na(retained_2023)),
      nonconsenter_in_export = !C & (raw_matched_2023 | retained_2023),
      delivery_conflict = invitation_not_delivered & (started_2023 | retained_2023),
      # The team's retained file drops duplicate 2023 emails, so a complete raw
      # response (E2 submitted, gc = 1) missing from it was removed as a duplicate.
      missing_from_retained = !retained_2023 & raw_reached_2023 & gc_pass_2023,
      has_status_conflict = can_check_exports &
        (nonconsenter_in_export | delivery_conflict),
      raw_confirms_retention = raw_matched_2023 &
        raw_reached_2023 %in% TRUE & gc_pass_2023 %in% TRUE &
        !(ineligible_2023 %in% TRUE) & !(screened_out_2023 %in% TRUE)
    ) %>%
    mutate(
      status_2023 = case_when(
        !(eligible_logit %in% TRUE) ~ NA_character_,
        has_status_conflict ~ NA_character_,

        # Recontact in 2021
        email_not_provided ~ "NE",
        opted_out_of_contact ~ "OO",
        is.na(C) | is.na(retained_2023) ~ NA_character_,

        # Retention, delivery and response in 2023
        retained_2023 ~ "RT",
        attempt_conflict_2023 ~ NA_character_,
        invitation_not_delivered ~ "ND",
        !started_2023 ~ "NR",

        # Among starters, eligibility takes precedence over quality and breakoff.
        started_2023 & ineligible_2023 ~ "IE",
        started_2023 & !ineligible_2023 & missing_from_retained ~ "SO",
        started_2023 & !ineligible_2023 & screened_out_2023 ~ "SO",
        started_2023 & !ineligible_2023 & !screened_out_2023 & !raw_reached_2023 ~ "BO"
      ),
      status_2023_issue = case_when(
        !(eligible_logit %in% TRUE) ~ NA_character_,
        is.na(D1) ~ "email_lookup_unknown",
        is.na(C) ~ "consent_unknown",
        nonconsenter_in_export ~ "nonconsenter_in_export",
        C & is.na(retained_2023) ~ "missing_link_id",
        delivery_conflict ~ "delivery_conflict",
        retained_2023 & !is.na(raw_matched_2023) & !raw_confirms_retention ~ "retained_export_mismatch",
        missing_from_retained ~ "missing_from_retained",
        attempt_conflict_2023 ~ "tied_attempts",
        is.na(status_2023) ~ "start_or_exclusion_unresolved"
      ),
      screening_reason_2023 = if_else(
        status_2023 %in% "SO" & missing_from_retained %in% TRUE,
        "Duplicate 2023 email",
        screening_reason_2023
      )
    )

  df_recoded <- panel
  df_recoded$status_2023_issue <- df_status$status_2023_issue
  df_recoded$status_2023 <- df_status$status_2023
  df_recoded$screening_reason_2023 <- df_status$screening_reason_2023

  return(df_recoded)
}
