recode_active <- function(df) {
  print("Recoding active variable")

  df_recoded <- df %>%
    mutate(
      iv_walk_days = e15b_walk_exercise_days_week %>%
        as.numeric() %>%
        case_when(
          . <= 0 ~ 1,
          . > 0 & . <= 7 ~ 2,
          TRUE ~ NA_real_
        ) %>%
        haven::labelled(
          labels = c(
            "No" = 1,
            "Yes" = 2
          )
        ),
      iv_bike_days = e15d_bike_exercise_days_week %>%
        as.numeric() %>%
        case_when(
          . <= 0 ~ 1,
          . > 0 & . <= 7 ~ 2,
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
