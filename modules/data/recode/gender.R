recode_gender <- function(df, diagnostic_rows = seq_len(nrow(df))) {
  print("Recoding gender variable")

  df_recoded <- df %>%
    mutate(
      iv_gender = case_when(
        b05_gender == 1 ~ 1,
        b05_gender == 2 | b05_gender == 3 ~ 2
      ) %>%
        labelled(
          labels = c(
            "Women" = 1,
            "Non-Women" = 2
          )
        )
    )

  # Check if any of the gender variable is NA
  if (!is.null(diagnostic_rows)) {
    print_values_with_na(df_recoded[diagnostic_rows, ], iv_gender, b05_gender)
  }

  return(df_recoded %>% select(-b05_gender))
}
