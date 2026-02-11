recode_work <- function(df) {
  print("Recoding work variable")

  df_recoded <- df %>%
    mutate(
      c07a_work_location_primary_2021 = pmax(
        c07a_work_location_primary_2021,
        0
      ),
      c07c_work_location_home_2021 = pmax(c07c_work_location_home_2021, 0),
      iv_work_status = case_when(
        (c02_work_full_2021_dv != 1 &
          c02_work_part_2021_dv != 1 &
          c02_work_self_employ_2021_dv != 1 &
          c02_work_2jobs_2021_dv != 1 &
          c02_work_unpaid_2021_dv != 1 &
          c02_work_other_2021_dv != 1) |
          (c07a_work_location_primary_2021 <= 2 &
            c07c_work_location_home_2021 <= 2) ~ 0,
        c07a_work_location_primary_2021 - c07c_work_location_home_2021 >= 2 ~ 1,
        c07c_work_location_home_2021 - c07a_work_location_primary_2021 >= 2 ~ 2,
        c07c_work_location_home_2021 - c07a_work_location_primary_2021 < 2 &
          c07a_work_location_primary_2021 - c07c_work_location_home_2021 <
            2 ~ 3,
      ) %>%
        labelled(
          labels = c(
            "Remote Worker" = 0,
            "Hybrid Worker" = 1,
            "Commuter" = 2,
            "Not Working / Small Worker" = 3
          )
        )
    )

  # Check if any of the work variable is NA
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
