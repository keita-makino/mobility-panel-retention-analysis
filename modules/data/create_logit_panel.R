# Every 2021 record with its 2023 links and status, the recontact
# disposition and the A3c/A3d exclusions. eligible_logit marks the Chapter 3
# population; status_2023 is set for that population only. eligible_logit_s5
# adds the gc = 5 records back for sensitivity S5.
create_logit_panel <- function(df, data) {
  df_panel <- df %>%
    left_join(
      data$data_logit_email,
      by = c("meta_response_id" = "ResponseId"),
      na_matches = "never",
      relationship = "many-to-one"
    ) %>%
    join_status_2023(data$data_2023, data$data_2023_all) %>%
    recode_logit_disposition() %>%
    flag_logit_exclusions(
      data$data_2023,
      data$data_2023_all,
      data$data_logit_email_text
    ) %>%
    mutate(
      eligible_logit = get_logit_eligibility(
        passes_2021_screen,
        logit_first_time,
        is_ca,
        logit_exclusion
      ),
      eligible_logit_s5 = get_logit_eligibility(
        passes_2021_screen | logit_gc5_2021,
        logit_first_time,
        is_ca,
        logit_exclusion_s5
      )
    ) %>%
    assign_status_2023()

  return(df_panel)
}
