recode_distribution_channel <- function(df) {
  print("Recoding distribution channel variable")

  df_recoded <- df %>%
    mutate(
      iv_distribution = case_when(
        meta_distribution_channel == "opinion_panel" ~ 1,
        meta_distribution_channel == "mail_online" |
          meta_distribution_channel == "convenience" ~ 2,
        meta_distribution_channel == "longitudinal" ~ 3
      ) %>%
        labelled(
          labels = c(
            "Opinion Panel" = 1,
            "Mail Online / Convenience" = 2,
            "Longitudinal" = 3
          )
        )
    )

  # Check if any of the age variable is NA
  print_values_with_na(df_recoded, meta_distribution_channel)

  return(df_recoded)
}
