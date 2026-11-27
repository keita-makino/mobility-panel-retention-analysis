# Original recruitment source, at the finest granularity the data supports.
# The 2018 cohort's UID is always "18YO...", so its 4th character does not
# carry the original source; UID_OLD does. A 4th character of "L" claims
# longitudinal as the first-entry channel, which cannot happen.
assign_recruitment_source <- function(df) {
  irregular_cases <- read_csv(
    file.path("dist", "data", "irregular_longitudinal_recode.csv"),
    show_col_types = FALSE
  ) %>%
    transmute(
      meta_response_id,
      irregular_source = case_when(
        str_starts(recoded_results, "invalid-") ~
          NA_character_,
        str_detect(recoded_results, "opinion") ~
          "longitudinal-opinion",
        str_detect(recoded_results, "convenience") ~
          "longitudinal-convenience",
        str_detect(recoded_results, "mail") ~
          "longitudinal-paper",
        TRUE ~ NA_character_
      )
    )

  df %>%
    left_join(irregular_cases, by = "meta_response_id") %>%
    mutate(
      recruitment_source = case_when(
        meta_distribution_channel == "opinion_panel" ~ "opinion",
        meta_distribution_channel == "convenience" ~ "convenience",
        meta_distribution_channel == "mail_online" ~ "mail",
        meta_distribution_channel == "longitudinal" &
          str_sub(UID, 4, 4) == "L" ~ irregular_source,
        meta_distribution_channel == "longitudinal" &
          str_sub(UID_OLD, 1, 1) %in% c("4", "5") ~ "longitudinal-paper",
        meta_distribution_channel == "longitudinal" &
          str_sub(UID, 4, 4) == "O" ~ "longitudinal-opinion",
        meta_distribution_channel == "longitudinal" &
          str_sub(UID, 4, 4) == "C" ~ "longitudinal-convenience",
        TRUE ~ NA_character_
      )
    ) %>%
    select(-irregular_source)
}

# Consolidation into the four analytical channels used in the model.
# NA marks records excluded from the analytic sample.
CHANNEL_MAP <- c(
  "opinion"                  = 1,
  "convenience"              = 2,
  "mail"                     = 2,
  "longitudinal-opinion"     = 3,
  "longitudinal-paper"       = 4,
  "longitudinal-convenience" = 4
)

recode_distribution_channel <- function(df, data_2018_uid = DATA$data_2018_uid) {
  print("Recoding distribution channel variable")

  df_recoded <- df %>%
    left_join(data_2018_uid, by = c("UID" = "UID")) %>%
    assign_recruitment_source() %>%
    mutate(
      iv_distribution = unname(CHANNEL_MAP[recruitment_source]) %>%
        labelled(
          labels = c(
            "Opinion-panel" = 1,
            "Non-opinion-panel" = 2,
            "Longitudinal opinion-panel" = 3,
            "Longitudinal non-opinion-panel" = 4
          )
        )
    )

  # Print the distribution of the recoded variable, including NA values.
  print_values_with_na(df_recoded, meta_distribution_channel)

  return(df_recoded)
}
