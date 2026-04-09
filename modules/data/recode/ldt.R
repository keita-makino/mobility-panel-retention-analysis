recode_ldt <- function(df) {
  print("Recoding ldt variable")

  df_recoded <- df %>%
    mutate(
      car = e11a_ldt_leisure_car_2021 %>% as.numeric() %>% pmax(0),
      air = e11a_ldt_leisure_air_2021 %>% as.numeric() %>% pmax(0),
      other = e11a_ldt_leisure_other_2021 %>% as.numeric() %>% pmax(0),
      sum = rowSums(pick(car, air, other), na.rm = TRUE),
      iv_ldt = case_when(
        is.na(car) & is.na(air) & is.na(other) ~ NA_real_,
        sum == 0 ~ 1,
        sum <= 6 ~ 2,
        sum <= 183 ~ 3,
        TRUE ~ NA_real_
      ) %>%
        labelled(
          labels = c(
            "None" = 1,
            "6 trips or less" = 2,
            "More than 6 trips" = 3
          )
        )
    ) %>%
    select(-car, -air, -other, -sum)

  print_values_with_na(df_recoded, iv_ldt, starts_with("e11a_ldt_leisure_"))

  return(df_recoded %>% select(-starts_with("e11a_ldt_leisure_")))
}
