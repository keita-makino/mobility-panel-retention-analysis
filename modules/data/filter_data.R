filter_data <- function(df) {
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

  df_filtered <- df %>%
    filter(
      # Exclude if any of the iv or dv variables is NA
      !if_any(starts_with(c("iv_", "dv_", "att_")), is.na)
    ) %>%
    mutate(dv_retention = dv_retention - 1)

  return(df_filtered)
}
