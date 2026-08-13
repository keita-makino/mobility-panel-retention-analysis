compute_c_flatlining <- function(df) {
  print("Computing flatlining score for section c matrix")

  cols = c(
    "c11b_concerned_health_impact_of_covid19",
    "c11d_relaxed_precautions_as_vaccines",
    "c11f_concerned_economic_impact_of_covid19",
    "c11h_raise_taxes_universal_healthcare",
    "c11l_satisfied_eshop",
    "c11n_contact_others_with_virtual_means",
    "c11p_tighter_budget",
    "c11q_enjoy_eshop",
    "c11r_prefer_physical_shop"
  )

  df_recoded = df %>%
    mutate(
      across(
        cols,
        ~ as.numeric(.) %>% na_if(-99999)
      )
    ) %>%
    rowwise() %>%
    mutate(
      eng_c_matrix_low_variance = case_when(
        var(
          c_across(
            cols
          ),
          na.rm = TRUE
        ) <=
          0.25 ~ 2,
        var(
          c_across(
            cols
          ),
          na.rm = TRUE
        ) >
          0.25 ~ 1,
        TRUE ~ NA_real_
      ) %>%
        factor(
          levels = c(1, 2),
          labels = c("No", "Yes")
        )
    ) %>%
    ungroup()

  print_values_with_na(
    df_recoded,
    eng_c_matrix_low_variance,
    c(
      "c11b_concerned_health_impact_of_covid19",
      "c11d_relaxed_precautions_as_vaccines",
      "c11f_concerned_economic_impact_of_covid19",
      "c11h_raise_taxes_universal_healthcare",
      "c11l_satisfied_eshop",
      "c11n_contact_others_with_virtual_means",
      "c11p_tighter_budget",
      "c11q_enjoy_eshop",
      "c11r_prefer_physical_shop"
    )
  )

  return(
    df_recoded
  )
}
