# One row per 2021 record for the Chapter 3 flow table (the replacement of
# Table 3.1): its column, each step from 2021 to the 2023 outcome under the
# Table 1 rules, applied to first-time and longitudinal respondents alike,
# and its place in the current ICLV data (`database`).
#
# Columns: OP, Convenience, Mail-online (first-timers, `logit_channel`);
# L-OP and L-Non-OP (longitudinal, from recode_distribution_channel(), as in
# the ICLV); "L, source unknown" for longitudinal records whose recruitment
# source cannot be traced (outside the table).
#
# First-timers keep their Table 1 values (`logit_exclusion_s5`,
# `eligible_logit`, D1, D2, C, `status_2023`). Longitudinal respondents get
#   - the A3d rule from flag_flow_exclusions() (not A3c, and not the
#     kept-side part of A3d);
#   - D1 = entered the 2021 email (the gift-card contact item), D2 = checked
#     the EN02 opt-out box, C = D1 and not D2, as for convenience and
#     mail-online;
#   - status_2023 from assign_status_2023() with their own population.
# No email leaves this function; `iclv_email_present` is a flag.
get_flow_panel <- function(database, data) {
  as_text <- function(x) {
    x <- as.character(haven::zap_labels(haven::zap_missing(x)))
    x[x %in% ""] <- NA_character_
    x
  }
  as_flag <- function(x) as.logical(haven::zap_labels(x))

  panel <- get_ca_data(data$data_2021, data$data_zip, keep_all = TRUE) %>%
    create_logit_panel(data)
  if (!identical(as.character(panel$meta_response_id), as.character(database$meta_response_id))) {
    stop("The rebuilt panel does not line up with the database rows.", call. = FALSE)
  }
  if (!identical(panel$status_2023, as_text(database$status_2023)) ||
    !identical(panel$eligible_logit %in% TRUE, as_flag(database$eligible_logit) %in% TRUE)) {
    stop("The rebuilt panel differs from the database. Rebuild the database first.", call. = FALSE)
  }

  email_longitudinal <- load_longitudinal_email_2021(CONFIG$DATA_ZIP_PATH)
  panel <- panel %>%
    flag_flow_exclusions(
      data$data_2023,
      data$data_2023_all,
      bind_rows(data$data_logit_email_text, email_longitudinal$text)
    )

  source <- recode_distribution_channel(
    panel %>% select(UID, meta_response_id, meta_distribution_channel),
    data$data_2018_uid
  )
  if (!identical(source$meta_response_id, panel$meta_response_id)) {
    stop("The recruitment source changed the number or order of rows.", call. = FALSE)
  }
  source <- source$recruitment_source

  first_time <- panel$logit_first_time %in% TRUE
  longitudinal <- as.character(panel$meta_distribution_channel) %in% "longitudinal"
  channel <- case_when(
    first_time ~ as.character(convert_labelled_to_factor(panel$logit_channel)),
    longitudinal & source %in% "longitudinal-opinion" ~ "L-OP",
    longitudinal & source %in% c("longitudinal-paper", "longitudinal-convenience") ~ "L-Non-OP",
    longitudinal ~ "L, source unknown"
  )
  l_source <- case_when(
    longitudinal & source %in% "longitudinal-paper" ~ "Paper",
    longitudinal & source %in% "longitudinal-convenience" ~ "Convenience"
  )

  ca <- panel$zip_status_2021 %in% "CA"
  finished <- panel$passes_2021_screen | panel$logit_gc5_2021 | panel$logit_gc_blank_2021
  a3d_reasons <- c("2023 duplicate", "2023 email match")
  l_known <- channel %in% c("L-OP", "L-Non-OP")
  l_population <- l_known & panel$passes_2021_screen & ca &
    !panel$flow_exclusion %in% a3d_reasons

  # Longitudinal consent and 2023 status, by the first-timer rules.
  l_entered <- email_longitudinal$entered$email_entered_2021[
    match(as.character(panel$meta_response_id), email_longitudinal$entered$ResponseId)
  ]
  opted_out <- as.numeric(haven::zap_labels(panel$en02_future_recruitment_dv)) %in% 1
  panel_l <- panel %>%
    mutate(
      eligible_logit = l_population,
      D1 = if_else(longitudinal, l_entered, D1),
      D2 = case_when(
        longitudinal & D1 & opted_out ~ TRUE,
        longitudinal & D1 ~ FALSE,
        longitudinal ~ NA,
        TRUE ~ D2
      ),
      C = case_when(
        longitudinal & !D1 ~ FALSE,
        longitudinal & D1 ~ !D2,
        longitudinal ~ NA,
        TRUE ~ C
      )
    ) %>%
    assign_status_2023()

  pick <- function(column) if_else(longitudinal, panel_l[[column]], panel[[column]])
  dv_retention <- as.numeric(haven::zap_labels(database$dv_retention))

  flow <- tibble(
    meta_response_id = as.character(panel$meta_response_id),
    channel = channel,
    l_source = l_source,
    first_time = first_time,
    longitudinal = longitudinal,
    zip_status = panel$zip_status_2021,
    passes = panel$passes_2021_screen,
    gc5 = panel$logit_gc5_2021,
    gc_blank = panel$logit_gc_blank_2021,
    finished = if_else(longitudinal, panel$passes_2021_screen, finished),
    ca = ca,
    exclusion = if_else(longitudinal, panel$flow_exclusion, panel$logit_exclusion_s5),
    population = if_else(longitudinal, l_population, panel$eligible_logit %in% TRUE),
    D1 = pick("D1"),
    D2 = pick("D2"),
    C = pick("C"),
    status = pick("status_2023"),
    issue = pick("status_2023_issue"),
    reason = pick("screening_reason_2023"),
    ca_2023 = panel$is_ca_2023,
    retained_2023 = panel$retained_2023,
    raw_matched = panel$raw_matched_2023,
    raw_reached = panel$raw_reached_2023,
    gc_pass = panel$gc_pass_2023,
    # The ICLV's own refusal rule (recode_retention()), for the reconciliation.
    iclv_email_present = !is.na(panel$email),
    iclv_opted_out = opted_out,
    iclv_in_data = !is.na(dv_retention),
    iclv_complete = as_flag(database$eligible_iclv) %in% TRUE,
    iclv_outcome = dv_retention
  )

  return(flow)
}
