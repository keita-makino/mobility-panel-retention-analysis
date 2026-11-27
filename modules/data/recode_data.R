recode_shared_controls <- function(df, diagnostic_rows = seq_len(nrow(df))) {
  df %>%
    recode_age(diagnostic_rows) %>%
    recode_gender(diagnostic_rows) %>%
    recode_education(diagnostic_rows) %>%
    recode_neighborhood(diagnostic_rows) %>%
    recode_children(diagnostic_rows) %>%
    recode_work(diagnostic_rows)
}

recode_data <- function(df, rent_by_zip = DATA$data_rent, shared_controls_recoded = FALSE) {
  if (!shared_controls_recoded) {
    df <- recode_shared_controls(df)
  }

  df_recoded <- df %>%
    recode_income(rent_by_zip) %>%
    recode_ldt() %>%
    recode_ridehailing() %>%
    recode_transit() %>%
    recode_eshopping() %>%
    recode_active() %>%
    recode_retention() %>%
    recode_attitudes()

  return(df_recoded)
}
