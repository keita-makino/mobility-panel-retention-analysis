filter_data <- function(df, keep_all = FALSE) {
  filter_variables <- df %>%
    select(starts_with(c("iv_", "dv_", "att_"))) %>%
    names()
  missing_matrix <- is.na(df[filter_variables])
  rows_to_exclude <- rowSums(missing_matrix) > 0

  filter_summary <- tibble(
    variable = filter_variables,
    n_missing = colSums(missing_matrix),
    n_excluded_solely = colSums(
      missing_matrix & rowSums(missing_matrix) == 1
    )
  ) %>%
    mutate(
      pct_missing = n_missing / nrow(df) * 100,
      n_excluded_with_other_missing = n_missing - n_excluded_solely
    )

  dir.create(file.path("dist", "data"), recursive = TRUE, showWarnings = FALSE)
  write_csv(filter_summary, file.path("dist", "data", "filter_na_summary.csv"))

  message(
    "Filtering missing model variables: ",
    sum(rows_to_exclude),
    " of ",
    nrow(df),
    " rows excluded."
  )

  if (keep_all) {
    return(df %>% mutate(eligible_iclv = !rows_to_exclude, dv_retention = dv_retention - 1))
  }

  df_filtered <- df %>%
    filter(!rows_to_exclude) %>%
    mutate(dv_retention = dv_retention - 1)

  return(df_filtered)
}
