# Days walking or bicycling for leisure or exercise (Q15). Code -99999 as
# zero days and leave empty strings in the missing category.
recode_logit_active <- function(df) {
  print("Recoding logit active variables")

  df_recoded <- df %>%
    mutate(
      .walk_days = suppressWarnings(as.numeric(as.character(e15b_walk_exercise_days_week))),
      .bike_days = suppressWarnings(as.numeric(as.character(e15d_bike_exercise_days_week))),
      logit_walking = case_when(
        .walk_days %in% c(-99999, 0) ~ 1,
        .walk_days %in% 1:2 ~ 2,
        .walk_days %in% 3:7 ~ 3,
        TRUE ~ 4
      ) %>%
        labelled(
          labels = c(
            "none" = 1,
            "1_to_2_days" = 2,
            "3_plus_days" = 3,
            "missing" = 4
          )
        ),
      logit_bicycling = case_when(
        .bike_days %in% c(-99999, 0) ~ 1,
        .bike_days %in% 1:2 ~ 2,
        .bike_days %in% 3:7 ~ 3,
        TRUE ~ 4
      ) %>%
        labelled(
          labels = c(
            "none" = 1,
            "1_to_2_days" = 2,
            "3_plus_days" = 3,
            "missing" = 4
          )
        )
    ) %>%
    select(-.walk_days, -.bike_days)

  return(df_recoded)
}
