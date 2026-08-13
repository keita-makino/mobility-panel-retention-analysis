compute_scores <- function(df) {
  print("Computing scores")

  df_scored = df %>%
    compute_timer_score() %>%
    compute_comments_sentiment() %>%
    compute_c_flatlining() %>%
    compute_late_trap()

  return(df_scored)
}
