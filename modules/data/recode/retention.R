recode_retention <- function(df) {
  print("Recoding retention variable")

  df_recoded <- df %>%
    mutate(
      dv_retention = case_when(
        en02_future_recruitment_dv == 1 | is.na(email) ~ 1,
        is.na(ExternalReference) ~ 2,
        !is.na(ExternalReference) ~ 3
      ) %>%
        labelled(
          labels = c(
            "Refused" = 1,
            "Not participated" = 2,
            "Participated" = 3
          )
        )
    )

  print_values_with_na(
    df_recoded,
    dv_retention,
    c(en02_future_recruitment_dv, ExternalReference, email)
  )

  export_retention_counts(df_recoded)

  df_recoded = df_recoded %>%
    filter(dv_retention != 1) %>%
    mutate(dv_retention = dv_retention - 1)

  return(df_recoded)
}

export_retention_counts <- function(df) {
  df %>%
    group_by(dv_retention, iv_distribution) %>%
    summarise(count = n()) %>%
    ungroup() %>%
    write_csv("dist/recode/retention_counts.csv")
}
