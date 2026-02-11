recode_children <- function(df) {
  print("Recoding children variable")

  df_recoded <- df %>%
    mutate(
      iv_children = case_when(
        d02b_hh_comp_under18 == 0 ~ 0,
        TRUE ~ 1
      ) %>%
        labelled(
          labels = c(
            "No" = 0,
            "Yes" = 1
          )
        )
    )

  # Check if any of the age variable is NA
  print_values_with_na(df_recoded, iv_children)

  return(df_recoded %>% select(-d02b_hh_comp_under18))
}
