# Bikeshare or shared scooter use: the most recent use of either service.
recode_logit_shared_mobility <- function(df) {
  print("Recoding logit shared mobility variable")

  bike_recency <- get_q7_recency(df, "e07c_freq_nikesharing")
  scooter_recency <- get_q7_recency(df, "e07d_freq_share_escooter")
  shared_recency <- get_pair_max(bike_recency, scooter_recency, 2)

  df_recoded <- df %>%
    mutate(
      logit_shared_mobility = case_when(
        shared_recency == 0 ~ 1,
        shared_recency == 1 ~ 2,
        shared_recency == 2 ~ 3,
        TRUE ~ 4
      ) %>%
        labelled(
          labels = c(
            "never" = 1,
            "not_last_30_days" = 2,
            "last_30_days" = 3,
            "missing" = 4
          )
        )
    )

  # Pool ever-use if under 5% of eligible first-timers used either service
  # in the last 30 days.
  is_eligible <- df$eligible_logit %in% TRUE
  if (any(is_eligible) && mean(shared_recency[is_eligible] %in% 2) < 0.05) {
    df_recoded <- df_recoded %>%
      mutate(
        logit_shared_mobility = case_when(
          bike_recency %in% 1:2 | scooter_recency %in% 1:2 ~ 2,
          bike_recency %in% 0 & scooter_recency %in% 0 ~ 1,
          TRUE ~ 3
        ) %>%
          labelled(
            labels = c(
              "never" = 1,
              "ever" = 2,
              "missing" = 3
            )
          )
      )
  }

  return(df_recoded)
}
