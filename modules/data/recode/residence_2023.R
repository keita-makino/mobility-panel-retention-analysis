# The retained 2023 export stores the geocoded home location in `home_state`
# as "<region code> <postal code>", for example "CA 95616". Values without a
# leading two-letter code (blank, ZIP first, place names) stay unknown.
recode_is_ca_2023 <- function(df) {
  logit_require_columns(df, "home_state")

  df_recoded <- df %>%
    mutate(
      .home_state = trimws(as.character(home_state)),
      is_ca_2023 = if_else(
        grepl("^[A-Z]{2} ", .home_state),
        substr(.home_state, 1, 2) == "CA",
        NA
      )
    ) %>%
    select(-.home_state)

  return(df_recoded)
}
