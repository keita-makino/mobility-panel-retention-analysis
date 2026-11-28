# Log of the income-band midpoint divided by annual ZIP rent, as iv_income.
# A California ZIP without a rent takes the median ZIP rent of the logit
# population (user decision), so only a missing income band leaves
# logit_income missing. The models then set it to 0 and add
# logit_income_missing (CONFIG$LOGIT_SPECS$zero_fill).
recode_logit_income <- function(df, rent_by_zip) {
  print("Recoding logit income variable")

  rent_lookup <- rent_by_zip %>%
    transmute(
      zip = as.character(zip),
      .logit_rent = if_else(
        is.finite(median_gross_rent) & median_gross_rent > 0,
        median_gross_rent,
        NA_real_
      )
    )
  if (anyDuplicated(na.omit(rent_lookup$zip))) {
    stop("Rent lookup contains duplicate ZIP codes.", call. = FALSE)
  }

  df_recoded <- df %>%
    left_join(rent_lookup, by = "zip", na_matches = "never")
  rent_fallback <- median(df_recoded$.logit_rent[df_recoded$eligible_logit %in% TRUE], na.rm = TRUE)
  message("Logit rent fallback (median monthly ZIP rent of the logit population): ", rent_fallback)

  df_recoded <- df_recoded %>%
    mutate(
      .logit_rent = if_else(
        is.na(.logit_rent) & is_ca %in% TRUE,
        rent_fallback,
        .logit_rent
      ),
      logit_income = adjusted_household_income(
        household_income_midpoint(b08_hh_income),
        .logit_rent
      ),
      logit_income_missing = !is.finite(logit_income)
    ) %>%
    select(-.logit_rent)

  return(df_recoded)
}
