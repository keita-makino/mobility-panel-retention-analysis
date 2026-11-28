# 2021 Q7 asks how recently carsharing, ridehailing, bikesharing and shared
# e-scooters were used (0 = never, 1 = not in the last 30 days, 2 = in the
# last 30 days). A blank row counts as never used when any row of Q7 is
# answered; an all-blank Q7 stays missing (committee rule).
get_q7_recency <- function(df, item) {
  values <- lapply(
    df[c(
      "e07a_freq_carsharing",
      "e07b_freq_ridehailing",
      "e07c_freq_nikesharing",
      "e07d_freq_share_escooter"
    )],
    function(x) {
      x <- as.numeric(haven::zap_labels(x))
      x[!x %in% 0:2] <- NA_real_
      x
    }
  )
  answered_any <- Reduce(`|`, lapply(values, function(x) !is.na(x)))

  recency <- values[[item]]
  recency[is.na(recency) & answered_any] <- 0

  return(recency)
}
