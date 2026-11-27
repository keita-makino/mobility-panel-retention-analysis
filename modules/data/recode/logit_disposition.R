recode_logit_disposition <- function(
  panel,
  invited_2023 = rep(NA, nrow(panel)),
  bounced_2023 = rep(NA, nrow(panel)),
  starts_observable = FALSE,
  missing_opt_out_is_no = FALSE
) {
  logit_require_columns(panel, c(
    "en02_future_recruitment_dv", "matched_2023", "started_2023", "returned_2023"
  ))
  for (flag in list(invited_2023, bounced_2023)) {
    if (!is.logical(flag) || !is.null(dim(flag)) || length(flag) != nrow(panel)) {
      stop("Invitation and bounce flags must have one logical value per row.", call. = FALSE)
    }
  }

  if ("logit_email_entered_2021" %in% names(panel)) {
    email_entered <- as.logical(panel$logit_email_entered_2021)
  } else {
    # Use the ZIP-derived email for panels built before the separate lookup.
    logit_require_columns(panel, "email")
    email_entered <- !is.na(panel$email) & nzchar(trimws(panel$email))
    if ("email_lookup_matched" %in% names(panel)) {
      email_entered[!(panel$email_lookup_matched %in% TRUE)] <- NA
    }
  }

  if ("recruitment_source" %in% names(panel)) {
    panel <- panel %>% mutate(
      logit_channel = case_when(
        recruitment_source == "opinion" ~ "OP",
        recruitment_source == "convenience" ~ "Convenience",
        recruitment_source == "mail" ~ "Mail-online"
      )
    )
  } else {
    panel <- panel %>% mutate(
      logit_channel = case_when(
        meta_distribution_channel == "opinion_panel" ~ "OP",
        meta_distribution_channel == "convenience" ~ "Convenience",
        meta_distribution_channel == "mail_online" ~ "Mail-online"
      )
    )
  }

  panel %>%
    mutate(
      logit_first_time = !is.na(logit_channel),
      D1 = if_else(logit_first_time, .env$email_entered, NA),
      D2 = case_when(
        D1 & logit_channel != "OP" & en02_future_recruitment_dv == 1 ~ TRUE,
        D1 & logit_channel != "OP" & !is.na(en02_future_recruitment_dv) ~ FALSE,
        D1 & logit_channel != "OP" & missing_opt_out_is_no ~ FALSE
      ),
      C = case_when(
        !D1 ~ FALSE,
        D1 & logit_channel == "OP" ~ TRUE,
        D1 ~ !D2
      ),
      D3 = if_else(logit_first_time, invited_2023, NA),
      D3_mismatch = D3 != C,
      D3_response_exception = C %in% FALSE & matched_2023,
      D4 = if_else(C %in% TRUE, bounced_2023, NA),
      D5 = if_else(C %in% TRUE & (starts_observable | matched_2023), started_2023, NA),
      R = if_else(C %in% TRUE, returned_2023, NA),
      # Model A includes known non-consenters, with a zero return outcome.
      R_all = if_else(C %in% FALSE, FALSE, R),
      logit_channel = logit_labelled(logit_channel, c("OP", "Convenience", "Mail-online"))
    )
}
