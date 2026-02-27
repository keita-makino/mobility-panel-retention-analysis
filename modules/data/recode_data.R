recode_data <- function(df) {
  df_recoded <- df %>%
    recode_age() %>%
    recode_gender() %>%
    recode_income() %>%
    recode_education() %>%
    recode_neighborhood() %>%
    recode_children() %>%
    recode_distribution_channel() %>%
    recode_work() %>%
    recode_ldt() %>%
    recode_ridehailing() %>%
    recode_transit() %>%
    recode_eshopping() %>%
    recode_active() %>%
    recode_retention() %>%
    recode_attitudes()

  return(df_recoded)
}
