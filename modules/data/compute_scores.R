compute_scores <- function(df) {
  print("Computing scores")

  df_scored = df %>%
    compute_timer_score() %>%
    compute_comments_sentiment()

  return(df_scored)
}
