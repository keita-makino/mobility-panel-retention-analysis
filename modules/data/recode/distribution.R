MANUAL_SOURCE_OP <- c("20128", "R_1r82apiHIGSxgfs")
MANUAL_SOURCE_NOP <- c(
  "40223", "50616", "51466",
  "R_1NaWrEiudzhHtKA", # "40141"
  "R_RtvVZIgGt3bWHoR", # "51385"
  "R_sFl8Zi5NYlHlaql" # "51390"
)

# Original recruitment source, at the finest granularity the data supports.
# The 2018 cohort's UID is always "18YO...", so its 4th character does not
# carry the original source; UID_OLD does. A 4th character of "L" claims
# longitudinal as the first-entry channel, which cannot happen.
assign_recruitment_source <- function(df) {
  df %>%
    mutate(
      recruitment_source = case_when(
        meta_external_reference %in% MANUAL_SOURCE_OP ~ "reassigned-opinion",
        meta_external_reference %in% MANUAL_SOURCE_NOP ~ "reassigned-nonopinion",
        meta_distribution_channel == "opinion_panel" ~ "opinion",
        meta_distribution_channel == "convenience" ~ "convenience",
        meta_distribution_channel == "mail_online" ~ "mail",
        meta_distribution_channel == "longitudinal" &
          str_sub(UID_OLD, 1, 1) %in% c("4", "5") ~ "longitudinal-paper",
        meta_distribution_channel == "longitudinal" &
          str_sub(UID, 4, 4) == "O" ~ "longitudinal-opinion",
        meta_distribution_channel == "longitudinal" &
          str_sub(UID, 4, 4) == "C" ~ "longitudinal-convenience",
        meta_distribution_channel == "longitudinal" &
          str_sub(UID, 4, 4) == "L" ~ "longitudinal-irregular",
        TRUE ~ NA_character_
      )
    )
}

# Consolidation into the four analytical channels used in the model.
# NA marks records excluded from the analytic sample.
CHANNEL_MAP <- c(
  "opinion"                  = 1,
  "convenience"              = 2,
  "mail"                     = 2,
  "longitudinal-opinion"     = 3,
  "reassigned-opinion"       = 3,
  "longitudinal-paper"       = 4,
  "longitudinal-convenience" = 4,
  "reassigned-nonopinion"    = 4,
  "longitudinal-irregular"   = NA_real_
)

recode_distribution_channel <- function(df) {
  print("Recoding distribution channel variable")

  df_recoded <- df %>%
    left_join(DATA$data_2018_uid, by = c("UID" = "UID")) %>%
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
