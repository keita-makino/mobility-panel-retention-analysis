compute_late_trap <- function(df) {
  print("Computing whether the respondent was caught in a late trap")

  df_recoded = df %>%
    mutate(
      eng_late_trap = if_else(
        g07f_trap_strongly_disagree != 1,
        2,
        1
      ) %>%
        factor(
          levels = c(1, 2),
          labels = c("No", "Yes")
        )
    )

  return(
    df_recoded
  )
}
