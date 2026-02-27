recode_active <- function(df) {
  print("Recoding active variable")

  df_recoded <- df %>%
    mutate(
      iv_walk_days = e15b_walk_exercise_days_week %>%
        as.numeric() %>%
        pmax(0) %>%
        log1p(),
      iv_bike_days = e15d_bike_exercise_days_week %>%
        as.numeric() %>%
        pmax(0) %>%
        log1p(),
    )

  print_values_with_na(df_recoded, iv_walk_days, e15b_walk_exercise_days_week)
  print_values_with_na(df_recoded, iv_bike_days, e15d_bike_exercise_days_week)

  return(
    df_recoded %>%
      select(-e15b_walk_exercise_days_week, -e15d_bike_exercise_days_week)
  )
}
