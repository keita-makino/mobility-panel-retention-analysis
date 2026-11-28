# Recruitment channel of 2021 first-time respondents, and their recontact
# disposition (D1-D5), consent (C) and return (R) for the Chapter 3 logits.
LOGIT_CHANNELS <- c(
  "OP" = 1,
  "Convenience" = 2,
  "Mail-online" = 3
)

recode_logit_disposition <- function(df) {
  print("Recoding logit disposition variables")

  df_recoded <- df %>%
    mutate(
      logit_channel = case_when(
        meta_distribution_channel == "opinion_panel" ~ 1,
        meta_distribution_channel == "convenience" ~ 2,
        meta_distribution_channel == "mail_online" ~ 3
      ) %>%
        labelled(labels = LOGIT_CHANNELS),
      logit_first_time = !is.na(logit_channel),
      D1 = if_else(logit_first_time, as.logical(logit_email_entered_2021), NA),
      # The 2021 opt-out item is a checkbox; an unchecked (blank) box means
      # consent. OP respondents were not asked.
      D2 = case_when(
        D1 & logit_channel != 1 & en02_future_recruitment_dv == 1 ~ TRUE,
        D1 & logit_channel != 1 ~ FALSE
      ),
      C = case_when(
        !D1 ~ FALSE,
        D1 & logit_channel == 1 ~ TRUE,
        D1 ~ !D2
      ),
      # No invitation or bounce records are available for 2023.
      D3 = NA,
      D3_mismatch = D3 != C,
      D3_response_exception = C %in% FALSE & matched_2023,
      D4 = NA,
      D5 = if_else(C %in% TRUE, started_2023, NA),
      R = if_else(C %in% TRUE, returned_2023, NA),
      # Model A includes known non-consenters, with a zero return outcome.
      R_all = if_else(C %in% FALSE, FALSE, R)
    )

  return(df_recoded)
}
