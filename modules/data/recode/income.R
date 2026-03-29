recode_income <- function(df) {
  print("Recoding income variable")

  df_recoded <- df %>%
    left_join(DATA$data_rent, by = "zip") %>%
    mutate(
      median_gross_rent = replace(
        median_gross_rent,
        is.na(median_gross_rent) | median_gross_rent == 0,
        median(median_gross_rent[
          !is.na(median_gross_rent) & median_gross_rent > 0
        ])
      ),
      income_base = case_when(
        b08_hh_income == 1 ~ 12500,
        b08_hh_income == 2 ~ 37500,
        b08_hh_income == 3 ~ 62500,
        b08_hh_income == 4 ~ 87500,
        b08_hh_income == 5 ~ 125000,
        b08_hh_income == 6 ~ 175000,
        b08_hh_income == 7 ~ 250000
      ),
      iv_income = log(income_base / (12 * median_gross_rent))
    )

  # Check if any of the age variable is NA
  print_values_with_na(df_recoded, iv_income, b08_hh_income)

  return(df_recoded %>% select(-b08_hh_income, -median_gross_rent))
}
