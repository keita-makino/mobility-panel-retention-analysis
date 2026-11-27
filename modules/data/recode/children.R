recode_children <- function(df, diagnostic_rows = seq_len(nrow(df))) {
  print("Recoding children variable")

  df_recoded <- df %>%
    mutate(
      iv_children = case_when(
        d02b_hh_comp_under18 == -99999 ~ 1,
        d02b_hh_comp_under18 == 0 ~ 1,
        d02b_hh_comp_under18 > 0 ~ 2
      ) %>%
        labelled(
          labels = c(
            "No" = 1,
            "Yes" = 2
          )
        )
    )

  # Check if any of the age variable is NA
  if (!is.null(diagnostic_rows)) {
    print_values_with_na(df_recoded[diagnostic_rows, ], iv_children, d02b_hh_comp_under18)
  }

  return(df_recoded %>% select(-d02b_hh_comp_under18))
}
