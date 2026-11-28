recode_logit_ridehailing <- function(df) {
  print("Recoding logit ridehailing variable")

  ridehailing_recency <- get_q7_recency(df, "e07b_freq_ridehailing")

  df_recoded <- df %>%
    mutate(
      logit_ridehailing = case_when(
        ridehailing_recency == 0 ~ 1,
        ridehailing_recency == 1 ~ 2,
        ridehailing_recency == 2 ~ 3,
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

  return(df_recoded)
}
