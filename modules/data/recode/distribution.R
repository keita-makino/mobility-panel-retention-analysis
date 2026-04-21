recode_distribution_channel <- function(df) {
  print("Recoding distribution channel variable")

  df_recoded <- df %>%
    left_join(
      DATA$data_2018_uid,
      by = c("UID" = "UID")
    ) %>%
    mutate(
      iv_distribution = case_when(
        meta_external_reference %in%
          c("20128", "R_1r82apiHIGSxgfs") ~ 3,
        meta_external_reference %in%
          c(
            "40223",
            "50616",
            "51466",
            "R_1NaWrEiudzhHtKA",
            "R_RtvVZIgGt3bWHoR",
            "R_sFl8Zi5NYlHlaql"
          ) ~ 4,
        meta_distribution_channel == "opinion_panel" ~ 1,
        meta_distribution_channel == "convenience" ~ 2,
        meta_distribution_channel == "mail_online" ~ 2,
        meta_distribution_channel == "longitudinal" &
          (UID_OLD %>% str_sub(1, 1) == "4" |
            UID_OLD %>% str_sub(1, 1) == "5") ~ 4,
        meta_distribution_channel == "longitudinal" &
          UID %>% str_sub(4, 4) == "O" ~ 3,
        meta_distribution_channel == "longitudinal" &
          UID %>% str_sub(4, 4) == "C" ~ 4,
      ) %>%
        labelled(
          labels = c(
            "Opinion-panel" = 1,
            "Non-opinion-panel" = 2,
            "Longitudinal opinion-panel" = 3,
            "Longitudinal non-opinion-panel" = 4
          )
        )
    )

  # Check if any of the age variable is NA
  print_values_with_na(df_recoded, meta_distribution_channel)

  return(df_recoded)
}
