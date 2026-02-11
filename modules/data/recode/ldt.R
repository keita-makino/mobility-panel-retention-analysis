recode_ldt <- function(df) {
  print("Recoding ldt variable")

  df_recoded <- df %>%
    mutate(
      across(starts_with("e11a_ldt_leisure_"), ~ as.numeric(.) %>% pmax(0)),
      iv_ldt = case_when(
        # If all variables are NA, then NA
        all(is.na(pick(starts_with("e11a_ldt_leisure_")))) ~ NA_real_,
        TRUE ~ rowSums(pick(starts_with("e11a_ldt_leisure_"))) %>% log1p()
      )
    )

  print_values_with_na(df_recoded, iv_ldt, starts_with("e11a_ldt_leisure_"))

  return(df_recoded %>% select(-starts_with("e11a_ldt_leisure_")))
}
