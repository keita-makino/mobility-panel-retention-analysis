# Commute frequency, working at home and commute distance. Only known
# workers or students can activate these dummies: anyone else, including an
# unknown work status, gets the base category, because the
# working-or-studying control already captures them.
recode_logit_work <- function(df) {
  print("Recoding logit work variables")

  commute_distance <- convert_distance_to_miles(
    parse_typed_number(df$e02_distance_work_school_from_home_ml)$value,
    parse_typed_number(df$e02_distance_work_school_from_home_km)$value
  )
  # Tertile cut points among eligible workers and students.
  distance_breaks <- get_tertile_breaks(
    commute_distance[df$eligible_logit %in% TRUE & df$iv_working_or_studying %in% 2]
  )

  df_recoded <- df %>%
    mutate(
      logit_commute_frequency = case_when(
        !iv_working_or_studying %in% 2 ~ 1,
        c07a_work_location_primary_2021 %in% 0:2 ~ 1,
        c07a_work_location_primary_2021 == 3 ~ 2,
        c07a_work_location_primary_2021 %in% 4:5 ~ 3,
        TRUE ~ 4
      ) %>%
        labelled(
          labels = c(
            "less_than_weekly" = 1,
            "1_to_2_days" = 2,
            "3_plus_days" = 3,
            "missing" = 4
          )
        ),
      logit_remote_work = case_when(
        !iv_working_or_studying %in% 2 ~ 1,
        c07c_work_location_home_2021 %in% 0:2 ~ 1,
        c07c_work_location_home_2021 == 3 ~ 2,
        c07c_work_location_home_2021 %in% 4:5 ~ 3,
        TRUE ~ 4
      ) %>%
        labelled(
          labels = c(
            "less_than_weekly" = 1,
            "1_to_2_days" = 2,
            "3_plus_days" = 3,
            "missing" = 4
          )
        ),
      logit_commute_distance = case_when(
        !iv_working_or_studying %in% 2 ~ 1,
        commute_distance <= distance_breaks[1] ~ 1,
        commute_distance <= distance_breaks[2] ~ 2,
        commute_distance > distance_breaks[2] ~ 3,
        TRUE ~ 4
      ) %>%
        labelled(
          labels = c(
            "tertile_1" = 1,
            "tertile_2" = 2,
            "tertile_3" = 3,
            "missing" = 4
          ),
          label = paste(
            "Worker/student distance cut points (miles):",
            paste(format(distance_breaks, digits = 12), collapse = ", ")
          )
        )
    )

  return(df_recoded)
}
