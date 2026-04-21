recode_active <- function(df) {
  print("Recoding active variable")

  df_recoded <- df %>%
    mutate(
      e15b_walk_exercise_days_week = as.numeric(e15b_walk_exercise_days_week),
      e15d_bike_exercise_days_week = as.numeric(e15d_bike_exercise_days_week)
    ) %>%
    mutate(
      iv_walk_days = case_when(
        e15b_walk_exercise_days_week <= 0 ~ 1,
        e15b_walk_exercise_days_week > 0 &
          e15b_walk_exercise_days_week <= 7 ~ 2,
        TRUE ~ NA_real_
      ) %>%
        haven::labelled(
          labels = c(
            "No" = 1,
            "Yes" = 2
          )
        ),
      iv_bike_days = case_when(
        e15d_bike_exercise_days_week <= 0 ~ 1,
        e15d_bike_exercise_days_week > 0 &
          e15d_bike_exercise_days_week <= 7 ~ 2,
        TRUE ~ NA_real_
      ) %>%
        haven::labelled(
          labels = c(
            "No" = 1,
            "Yes" = 2
          )
        )
    )

  print_values_with_na(df_recoded, iv_walk_days, e15b_walk_exercise_days_week)
  print_values_with_na(df_recoded, iv_bike_days, e15d_bike_exercise_days_week)

  return(
    df_recoded %>%
      select(-e15b_walk_exercise_days_week, -e15d_bike_exercise_days_week)
  )
}
