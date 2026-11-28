recode_logit_data <- function(df, rent_by_zip) {
  df_recoded <- df %>%
    recode_logit_income(rent_by_zip) %>%
    recode_logit_vmt() %>%
    recode_logit_work() %>%
    recode_logit_modes() %>%
    recode_logit_transit() %>%
    recode_logit_ridehailing() %>%
    recode_logit_shared_mobility() %>%
    recode_logit_eshopping() %>%
    recode_logit_active()

  return(df_recoded)
}
