recode_education <- function(df, diagnostic_rows = seq_len(nrow(df))) {
  print("Recoding education variable")

  df_recoded <- df %>%
    mutate(
      iv_education = case_when(
        b07_educational_background <= 3 & b07_educational_background >= 1 ~ 1,
        b07_educational_background == 4 ~ 2,
        b07_educational_background >= 5 ~ 3
      ) %>%
        labelled(
          labels = c(
            "Less than Bachelor" = 1,
            "Bachelor" = 2,
            "Graduate or Professional" = 3
          )
        )
    )

  if (!is.null(diagnostic_rows)) {
    print_values_with_na(df_recoded[diagnostic_rows, ], iv_education, b07_educational_background)
  }

  return(df_recoded %>% select(-b07_educational_background))
}
