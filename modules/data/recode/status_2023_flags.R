recode_status_2023_flags <- function(df) {
  logit_require_columns(df, c("Timer_03_Page_Submit", "Timer_E2_Page_Submit", "gc", "A_i", "A_aa"))

  df_recoded <- df %>%
    ungroup() %>%
    mutate(
      reached_2023 = !is.na(Timer_E2_Page_Submit) & Timer_E2_Page_Submit != -88888,
      gc_pass_2023 = case_when(
        gc %in% c("", "-88888") ~ NA,
        TRUE ~ gc == 1
      ),
      # Provisional until any eligibility-based termination is confirmed.
      ineligible_2023 = FALSE,
      screening_reason_2023 = case_when(
        # The recorded termination code takes precedence when both checks appear.
        gc %in% "4" ~ "Speeder",
        A_i %in% c(1, 2, 3, 5) | A_aa %in% c(1, 3, 4, 5) ~ "Early attention check"
      ),
      screened_out_2023 = case_when(
        !is.na(screening_reason_2023) ~ TRUE,
        gc_pass_2023 ~ FALSE,
        !reached_2023 & is.na(gc_pass_2023) ~ FALSE,
        TRUE ~ NA
      ),
      started_2023 = case_when(
        # Timer_03 is used for the first Section A question page.
        !is.na(Timer_03_Page_Submit) & Timer_03_Page_Submit != -88888 ~ TRUE,
        reached_2023 ~ TRUE,
        ineligible_2023 ~ TRUE,
        screened_out_2023 ~ TRUE,
        is.na(screened_out_2023) ~ NA,
        TRUE ~ FALSE
      )
    )

  return(df_recoded)
}
