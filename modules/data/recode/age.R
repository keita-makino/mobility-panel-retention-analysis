recode_age <- function(df, diagnostic_rows = seq_len(nrow(df))) {
  print("Recoding age variable")

  df_recoded <- df %>%
    mutate(
      iv_age = (2021 - b01_yearborn) %>% as.numeric(),
      iv_age = case_when(
        iv_age < 35 ~ 1,
        iv_age < 55 ~ 2,
        iv_age >= 55 ~ 3
      ) %>%
        haven::labelled(
          labels = c(
            "18-34" = 1,
            "35-54" = 2,
            "55+" = 3
          )
        )
    )

  # Check if any of the age variable is NA
  if (!is.null(diagnostic_rows)) {
    print_values_with_na(df_recoded[diagnostic_rows, ], iv_age, b01_yearborn)
  }

  return(df_recoded %>% select(-b01_yearborn))
}
