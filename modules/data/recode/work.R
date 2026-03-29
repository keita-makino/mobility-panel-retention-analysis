recode_work <- function(df) {
  print("Recoding work variable")

  df_recoded <- df %>%
    mutate(
      iv_commute_frequency = pmax(
        c07a_work_location_primary_2021,
        0
      ),
      iv_remote_work_frequency = pmax(c07c_work_location_home_2021, 0),
      iv_work_status = case_when(
        (c02_work_full_2021_dv != 1 &
          c02_work_part_2021_dv != 1 &
          c02_work_self_employ_2021_dv != 1 &
          c02_work_2jobs_2021_dv != 1 &
          c02_work_unpaid_2021_dv != 1 &
          c02_work_other_2021_dv != 1) |
          (c07a_work_location_primary_2021 <= 2 &
            c07c_work_location_home_2021 <= 2) ~ 1,
        c07c_work_location_home_2021 - c07a_work_location_primary_2021 >= 2 ~ 2,
        c07c_work_location_home_2021 - c07a_work_location_primary_2021 < 2 &
          c07a_work_location_primary_2021 - c07c_work_location_home_2021 <
            2 ~ 3,
        c07a_work_location_primary_2021 - c07c_work_location_home_2021 >= 2 ~ 4,
      ) %>%
        labelled(
          labels = c(
            "Not Working / Small Worker" = 1,
            "Remote Worker" = 2,
            "Hybrid Worker" = 3,
            "Commuter" = 4
          )
        )
    ) %>%
    mutate(
      iv_commute_frequency = case_when(
        iv_commute_frequency == 0 ~ 0,
        iv_commute_frequency == 1 ~ 0.1,
        iv_commute_frequency == 2 ~ 0.5,
        iv_commute_frequency == 3 ~ 1.5,
        iv_commute_frequency == 4 ~ 3.5,
        iv_commute_frequency == 5 ~ 5.5,
        TRUE ~ NA_real_
      ),
      iv_remote_work_frequency = case_when(
        iv_remote_work_frequency == 0 ~ 0,
        iv_remote_work_frequency == 1 ~ 0.1,
        iv_remote_work_frequency == 2 ~ 0.5,
        iv_remote_work_frequency == 3 ~ 1.5,
        iv_remote_work_frequency == 4 ~ 3.5,
        iv_remote_work_frequency == 5 ~ 5.5,
        TRUE ~ NA_real_
      )
    )

  # Check if any of the work variable is NA
  print_values_with_na(
    df_recoded,
    iv_commute_frequency,
    c(
      c02_work_full_2021_dv,
      c02_work_part_2021_dv,
      c02_work_self_employ_2021_dv,
      c02_work_2jobs_2021_dv,
      c02_work_unpaid_2021_dv,
      c02_work_other_2021_dv,
      c07a_work_location_primary_2021,
      c07c_work_location_home_2021
    )
  )

  print_values_with_na(
    df_recoded,
    iv_remote_work_frequency,
    c(
      c02_work_full_2021_dv,
      c02_work_part_2021_dv,
      c02_work_self_employ_2021_dv,
      c02_work_2jobs_2021_dv,
      c02_work_unpaid_2021_dv,
      c02_work_other_2021_dv,
      c07a_work_location_primary_2021,
      c07c_work_location_home_2021
    )
  )

  print_values_with_na(
    df_recoded,
    iv_work_status,
    c(
      c02_work_full_2021_dv,
      c02_work_part_2021_dv,
      c02_work_self_employ_2021_dv,
      c02_work_2jobs_2021_dv,
      c02_work_unpaid_2021_dv,
      c02_work_other_2021_dv,
      c07a_work_location_primary_2021,
      c07c_work_location_home_2021
    )
  )

  return(
    df_recoded %>%
      select(
        -c02_work_full_2021_dv,
        -c02_work_part_2021_dv,
        -c02_work_self_employ_2021_dv,
        -c02_work_2jobs_2021_dv,
        -c02_work_unpaid_2021_dv,
        -c02_work_other_2021_dv,
        -c07a_work_location_primary_2021,
        -c07c_work_location_home_2021
      )
  )
}
