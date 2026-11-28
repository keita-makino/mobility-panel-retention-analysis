LOGIT_CHANNELS <- c("OP", "Convenience", "Mail-online")

recode_logit_disposition <- function(panel) {
  panel %>%
    mutate(
      logit_channel = case_when(
        meta_distribution_channel == "opinion_panel" ~ "OP",
        meta_distribution_channel == "convenience" ~ "Convenience",
        meta_distribution_channel == "mail_online" ~ "Mail-online"
      )
    ) %>%
    mutate(
      logit_first_time = !is.na(logit_channel),
      D1 = if_else(logit_first_time, as.logical(logit_email_entered_2021), NA),
      # The 2021 opt-out item is a checkbox; an unchecked (blank) box means consent.
      D2 = case_when(
        D1 & logit_channel != "OP" & en02_future_recruitment_dv == 1 ~ TRUE,
        D1 & logit_channel != "OP" ~ FALSE
      ),
      C = case_when(
        !D1 ~ FALSE,
        D1 & logit_channel == "OP" ~ TRUE,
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
      R_all = if_else(C %in% FALSE, FALSE, R),
      logit_channel = logit_labelled(logit_channel, LOGIT_CHANNELS)
    )
}
