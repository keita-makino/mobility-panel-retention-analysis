recode_ridehailing <- function(df) {
  print("Recoding ridehailing variable")

  df_recoded <- df %>%
    mutate(
      iv_ridehailing = case_when(
        e07b_freq_ridehailing_trips == 0 | e07b_freq_ridehailing_trips == 1 ~ 0,
        is.na(e07b_freq_ridehailing_trips) ~ 0,
        T ~ e07b_freq_ridehailing_trips %>% as.numeric() %>% log1p()
      )
    )

  print_values_with_na(df_recoded, iv_ridehailing, e07b_freq_ridehailing_trips)

  return(df_recoded %>% select(-e07b_freq_ridehailing_trips))
}
