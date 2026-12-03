# Leisure bus or rail use: the higher frequency of the two, so transit use is
# measured without double-counting trips.
recode_logit_transit <- function(df) {
  print("Recoding logit transit variable")

  df_recoded <- df %>%
    mutate(
      # 0 or -99999 in the source = not available.
      # Recoded 1 = less than monthly, 2 = monthly,
      # 3 = weekly or more
      .bus = case_when(
        e05d_leisure_freq_public_bus_2021 %in% c(-99999, 0) ~ 0,
        e05d_leisure_freq_public_bus_2021 %in% 1:2 ~ 1,
        e05d_leisure_freq_public_bus_2021 == 3 ~ 2,
        e05d_leisure_freq_public_bus_2021 %in% 4:6 ~ 3
      ),
      .rail = case_when(
        e05e_leisure_freq_rail_train_2021 %in% c(-99999, 0) ~ 0,
        e05e_leisure_freq_rail_train_2021 %in% 1:2 ~ 1,
        e05e_leisure_freq_rail_train_2021 == 3 ~ 2,
        e05e_leisure_freq_rail_train_2021 %in% 4:6 ~ 3
      ),
      .transit = get_pair_max(.bus, .rail, 3),
      logit_transit = case_when(
        .transit == 1 ~ 1,
        .transit == 0 ~ 2,
        .transit == 2 ~ 3,
        .transit == 3 ~ 4,
        TRUE ~ 5
      ) %>%
        labelled(
          labels = c(
            "less_than_monthly" = 1,
            "not_available" = 2,
            "monthly" = 3,
            "weekly_or_more" = 4,
            "missing" = 5
          )
        )
    ) %>%
    select(-.bus, -.rail, -.transit)

  return(df_recoded)
}
