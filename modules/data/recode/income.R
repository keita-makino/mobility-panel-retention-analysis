household_income_midpoint <- function(income_code) {
  case_when(
    income_code == 1 ~ 12500,
    income_code == 2 ~ 37500,
    income_code == 3 ~ 62500,
    income_code == 4 ~ 87500,
    income_code == 5 ~ 125000,
    income_code == 6 ~ 175000,
    income_code == 7 ~ 250000
  )
}

adjusted_household_income <- function(income, monthly_rent) {
  log(income / (12 * monthly_rent))
}

recode_income <- function(df, rent_by_zip = DATA$data_rent) {
  print("Recoding income variable")

  df_recoded <- df %>%
    left_join(rent_by_zip, by = "zip") %>%
    mutate(
      median_gross_rent = replace(
        median_gross_rent,
        is.na(median_gross_rent) | median_gross_rent == 0,
        median(median_gross_rent[
          !is.na(median_gross_rent) & median_gross_rent > 0
        ])
      ),
      income_base = household_income_midpoint(b08_hh_income),
      iv_income = adjusted_household_income(income_base, median_gross_rent)
    )

  # Check if any of the age variable is NA
  print_values_with_na(df_recoded, iv_income, b08_hh_income)

  return(df_recoded %>% select(-b08_hh_income, -median_gross_rent))
}

logit_rent_lookup <- function(rent_by_zip) {
  rent_lookup <- rent_by_zip %>%
    transmute(
      zip = as.character(zip),
      .logit_rent = if_else(
        is.finite(median_gross_rent) & median_gross_rent > 0,
        median_gross_rent, NA_real_
      )
    )
  if (anyDuplicated(na.omit(rent_lookup$zip))) {
    stop("Rent lookup contains duplicate ZIP codes.", call. = FALSE)
  }
  rent_lookup
}

# Median monthly ZIP rent over the respondents in `df` whose ZIP has a rent,
# one value per respondent (the ICLV's iv_income takes it the same way on its
# own sample).
logit_median_rent <- function(df, rent_by_zip) {
  rent_lookup <- logit_rent_lookup(rent_by_zip)
  rent <- rent_lookup$.logit_rent[match(as.character(df$zip), rent_lookup$zip, incomparables = NA)]
  if (!any(is.finite(rent))) stop("No respondent has a ZIP rent.", call. = FALSE)
  stats::median(rent, na.rm = TRUE)
}

# `rent_fallback` replaces a missing ZIP rent for California rows only (the
# rent table covers California); other rows keep a missing income.
recode_logit_income <- function(df, rent_by_zip, rent_fallback = NULL) {
  rent_lookup <- logit_rent_lookup(rent_by_zip)
  if (!is.null(rent_fallback) &&
      (length(rent_fallback) != 1L || !is.finite(rent_fallback) || rent_fallback <= 0)) {
    stop("rent_fallback must be a positive monthly rent.", call. = FALSE)
  }
  if (!is.null(rent_fallback) && !"is_ca" %in% names(df)) {
    stop("rent_fallback needs the is_ca column.", call. = FALSE)
  }

  df %>%
    left_join(rent_lookup, by = "zip", na_matches = "never") %>%
    mutate(
      .logit_rent = if (is.null(rent_fallback)) .logit_rent else
        if_else(is.na(.logit_rent) & is_ca %in% TRUE, rent_fallback, .logit_rent),
      logit_income = adjusted_household_income(
        household_income_midpoint(b08_hh_income), .logit_rent
      ),
      # Committee (2026-11-26): the models set a missing income to 0 and add
      # this 0/1 dummy (CONFIG$LOGIT_SPECS$zero_fill); logit_income itself stays NA.
      logit_income_missing = !is.finite(logit_income)
    ) %>%
    select(-.logit_rent)
}
