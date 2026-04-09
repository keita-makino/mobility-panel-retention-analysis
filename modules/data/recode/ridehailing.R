recode_ridehailing <- function(df) {
  print("Recoding ridehailing variable")

  df_recoded <- df %>%
    mutate(
      trips = case_when(
        e07b_freq_ridehailing_trips %in%
          c("1`", "3 or 4", "Lift", "Lyft") ~ 1,
        T ~ as.numeric(e07b_freq_ridehailing_trips)
      ),
      iv_ridehailing = case_when(
        e07b_freq_ridehailing <= 0 | is.na(e07b_freq_ridehailing) ~ 1,
        e07b_freq_ridehailing == 1 ~ 2,
        e07b_freq_ridehailing == 2 &
          trips <= 100 ~ 3,
        T ~ NA_real_
      ) %>%
        labelled(
          labels = c(
            "Never" = 1,
            "Not in the last 30 days" = 2,
            "In the last 30 days" = 3
          )
        )
    )

  print_values_with_na(df_recoded, iv_ridehailing, e07b_freq_ridehailing_trips)

  return(df_recoded %>% select(-e07b_freq_ridehailing_trips))
}
