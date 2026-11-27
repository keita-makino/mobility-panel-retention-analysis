# Keep one set of observations per linked ID. Equally advanced attempts with
# different evidence are flagged so their order in the export cannot decide BO/SO/IE.
prepare_status_2023_attempts <- function(raw) {
  logit_require_columns(raw, c("ExternalReference", "Progress"))

  attempts <- raw %>%
    recode_status_2023_flags() %>%
    transmute(
      reference = trimws(as.character(ExternalReference)),
      progress = as.numeric(Progress),
      started_2023,
      reached_2023,
      gc_pass_2023,
      ineligible_2023,
      screened_out_2023,
      screening_reason_2023
    ) %>%
    filter(!is.na(reference), nzchar(reference)) %>%
    group_by(reference) %>%
    # E2 submission is a known milestone. Use recorded progress within it,
    # then prefer positive evidence of a start at the same progress.
    slice_max(reached_2023, n = 1) %>%
    slice_max(coalesce(progress, -Inf), n = 1) %>%
    slice_max(started_2023 %in% TRUE, n = 1) %>%
    select(-progress) %>%
    # Resolve the reason before checking whether the tied responses disagree on status.
    mutate(
      screening_reason_2023 = if_else(
        n_distinct(screening_reason_2023) == 1L,
        first(screening_reason_2023),
        NA_character_
      )
    ) %>%
    distinct() %>%
    mutate(attempt_conflict_2023 = n() > 1L) %>%
    summarise(
      across(everything(), ~ if_else(n_distinct(.x) == 1L, first(.x), NA)),
      .groups = "drop"
    )
  return(attempts)
}

join_status_2023 <- function(panel, retained, raw) {
  logit_require_columns(panel, "UID")
  logit_require_columns(retained, "ExternalReference")
  raw_available <- !is.null(raw)
  if (!raw_available) {
    # Older callers supplied only the retained export. No start/nonresponse
    # inference is possible for unmatched consenters in those panels.
    raw <- tibble(
      ExternalReference = character(),
      Timer_03_Page_Submit = numeric(),
      Timer_E2_Page_Submit = numeric(),
      gc = character(),
      A_i = numeric(),
      A_aa = numeric(),
      Progress = numeric()
    )
  }
  attempts <- prepare_status_2023_attempts(raw) %>%
    mutate(raw_matched_2023 = TRUE, .before = 1)
  retained_ids <- trimws(as.character(retained$ExternalReference))
  if (anyDuplicated(retained_ids[!is.na(retained_ids) & nzchar(retained_ids)])) {
    stop("Duplicate linked IDs in the retained export.", call. = FALSE)
  }
  if ("home_state" %in% names(retained)) {
    retained_home <- recode_is_ca_2023(retained) %>%
      transmute(reference = .env$retained_ids, is_ca_2023)
  } else {
    warning("Retained export has no home_state; is_ca_2023 is missing.", call. = FALSE)
    retained_home <- tibble(reference = retained_ids, is_ca_2023 = NA)
  }
  retained_home <- retained_home %>% filter(!is.na(reference), nzchar(reference))

  df_panel <- panel %>%
    # Replace any flags carried by an already joined panel.
    select(-any_of(c(setdiff(names(attempts), "reference"), "is_ca_2023"))) %>%
    mutate(
      .logit_uid = na_if(trimws(as.character(UID)), ""),
      retained_2023 = if_else(!is.na(.logit_uid), .logit_uid %in% .env$retained_ids, NA)
    ) %>%
    left_join(
      attempts,
      by = c(".logit_uid" = "reference"),
      na_matches = "never",
      relationship = "many-to-one"
    ) %>%
    # 2023 residence is known only for retained respondents.
    left_join(
      retained_home,
      by = c(".logit_uid" = "reference"),
      na_matches = "never",
      relationship = "many-to-one"
    ) %>%
    mutate(
      raw_matched_2023 = if_else(
        .env$raw_available & !is.na(.logit_uid),
        coalesce(raw_matched_2023, FALSE),
        NA
      ),
      # Keep the original E2 evidence for reconciling the two exports.
      raw_reached_2023 = reached_2023,
      started_2023 = retained_2023 | (raw_matched_2023 & started_2023),
      reached_2023 = retained_2023 | (raw_matched_2023 & reached_2023),
      passed_screens_2023 = retained_2023 | (reached_2023 & gc_pass_2023),
      matched_2023 = retained_2023 | raw_matched_2023,
      returned_2023 = retained_2023
    ) %>%
    select(-.logit_uid) %>%
    relocate(all_of(names(panel)))

  return(df_panel)
}
