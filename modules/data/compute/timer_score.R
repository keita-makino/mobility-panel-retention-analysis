compute_timer_score <- function(df) {
  print("Computing timer variable for section A")

  get_score <- function(.x) {
    case_when(
      .x < 1 ~ 2,
      .x < 2 ~ 1,
      TRUE ~ 0
    )
  }

  df_recoded <- df %>%
    mutate(
      a_timer_1 = Timer_07_Page_Submit / 10,
      a_timer_2 = Timer_08_Page_Submit / 9,
      a_timer_3 = Timer_09_Page_Submit / 11,
    ) %>%
    mutate(
      speeder_1 = get_score(a_timer_1),
      speeder_2 = get_score(a_timer_2),
      speeder_3 = get_score(a_timer_3)
    ) %>%
    mutate(
      eng_speeder_score_ordered = rowSums(select(., starts_with("speeder_"))),
      eng_speeder_score = if_else(
        eng_speeder_score_ordered > 0,
        2,
        1
      ),
      eng_timer_per_statement = rowMeans(select(., starts_with("a_timer_")), na.rm = TRUE)
    )

  return(
    df_recoded
  )
}
