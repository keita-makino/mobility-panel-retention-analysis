recode_transit <- function(df) {
  print("Recoding transit variable")

  df_recoded <- df %>%
    mutate(
      iv_leisure_bus = case_when(
        e05d_leisure_freq_public_bus_2021 == 0 ~ 1,
        e05d_leisure_freq_public_bus_2021 == 1 ~ 0,
        e05d_leisure_freq_public_bus_2021 == 2 ~ 0,
        e05d_leisure_freq_public_bus_2021 == 3 ~ 2,
        e05d_leisure_freq_public_bus_2021 == 4 ~ 2,
        e05d_leisure_freq_public_bus_2021 == 5 ~ 2,
        e05d_leisure_freq_public_bus_2021 == 6 ~ 2,
        e05d_leisure_freq_public_bus_2021 == -99999 ~ 0
      ) %>%
        labelled(
          labels = c(
            "Available" = 0,
            "Not available" = 1,
            "Used" = 2
          )
        ),
      iv_leisure_rail = case_when(
        e05e_leisure_freq_rail_train_2021 == 0 ~ 1,
        e05e_leisure_freq_rail_train_2021 == 1 ~ 0,
        e05e_leisure_freq_rail_train_2021 == 2 ~ 0,
        e05e_leisure_freq_rail_train_2021 == 3 ~ 2,
        e05e_leisure_freq_rail_train_2021 == 4 ~ 2,
        e05e_leisure_freq_rail_train_2021 == 5 ~ 2,
        e05e_leisure_freq_rail_train_2021 == 6 ~ 2,
        e05e_leisure_freq_rail_train_2021 == -99999 ~ 0
      ) %>%
        labelled(
          labels = c(
            "Available" = 0,
            "Not available" = 1,
            "Used" = 2
          )
        ),
    )

  print_values_with_na(df_recoded, iv_leisure_bus, e05d_leisure_freq_public_bus_2021)
  print_values_with_na(df_recoded, iv_leisure_rail, e05e_leisure_freq_rail_train_2021)

  return(
    df_recoded %>% select(-e05d_leisure_freq_public_bus_2021, -e05e_leisure_freq_rail_train_2021)
  )
}
