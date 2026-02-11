recode_retention <- function(df) {
  print("Recoding retention variable")

  df_recoded <- df %>%
    mutate(
      dv_retention = case_when(
        en02_future_recruitment_dv == 1 | is.na(email) ~ 0,
        is.na(ExternalReference) ~ 1,
        !is.na(ExternalReference) ~ 2
      ) %>%
        labelled(
          labels = c(
            "Refused" = 0,
            "Willing" = 1,
            "Participated" = 2
          )
        )
    )

  print_values_with_na(
    df_recoded,
    dv_retention,
    c(en02_future_recruitment_dv, ExternalReference, email)
  )

  return(df_recoded)
}
