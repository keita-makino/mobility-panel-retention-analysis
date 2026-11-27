recode_work <- function(df, diagnostic_rows = seq_len(nrow(df))) {
  print("Recoding work variable")

  df_recoded <- df %>%
    mutate(
      is_working = if_any(
        c(
          c02_work_full_2021_dv,
          c02_work_part_2021_dv,
          c02_work_self_employ_2021_dv,
          c02_work_2jobs_2021_dv,
          c02_work_unpaid_2021_dv,
          c02_work_other_2021_dv
        ),
        ~ .x == 1
      ),
      is_studying = if_any(
        c(
          c01_student_full_inperson_2021_dv,
          c01_student_full_online_2021_dv,
          c01_student_part_inperson_2021_dv,
          c01_student_part_online_2021_dv,
          c01_student_online_class_2021_dv
        ),
        ~ .x == 1
      ),
      is_neither_working_nor_studying = if_all(
        c(
          c02_work_full_2021_dv,
          c02_work_part_2021_dv,
          c02_work_self_employ_2021_dv,
          c02_work_2jobs_2021_dv,
          c02_work_unpaid_2021_dv,
          c02_work_other_2021_dv
        ),
        ~ !is.na(.x) & .x != 1
      ) & c01_student_not_2021_dv == 1,
      iv_working_or_studying = case_when(
        is_working | is_studying ~ 2,
        is_neither_working_nor_studying ~ 1,
        TRUE ~ NA_real_
      ) %>%
        labelled(
          labels = c(
            "Neither working nor studying" = 1,
            "Working or studying" = 2
          )
        ),
      iv_commute_frequency = case_when(
        iv_working_or_studying == 1 ~ 0,
        TRUE ~ pmax(c07a_work_location_primary_2021, 0)
      ),
      iv_remote_work_frequency = case_when(
        iv_working_or_studying == 1 ~ 0,
        TRUE ~ pmax(c07c_work_location_home_2021, 0)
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

  if (!is.null(diagnostic_rows)) {
    df_diagnostics <- df_recoded[diagnostic_rows, ]
    print_values_with_na(
      df_diagnostics,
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
      df_diagnostics,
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
      df_diagnostics,
      iv_working_or_studying,
      c(
        c01_student_full_inperson_2021_dv,
        c01_student_full_online_2021_dv,
        c01_student_part_inperson_2021_dv,
        c01_student_part_online_2021_dv,
        c01_student_online_class_2021_dv,
        c01_student_not_2021_dv,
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
  }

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
        -c07c_work_location_home_2021,
        -is_working,
        -is_studying,
        -is_neither_working_nor_studying
      )
  )
}
