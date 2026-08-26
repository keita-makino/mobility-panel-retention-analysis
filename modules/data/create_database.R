create_database <- function() {
  # Filter by California rows
  df_ca <- get_ca_data(DATA$data_2021, DATA$data_zip)
  message("1. after CA filter:  ", nrow(df_ca))

  # Merge 2021 and 2023 data
  df_panel <- get_panel_data(df_ca, DATA$data_2023)
  message("2. after 2023 join:  ", nrow(df_panel))

  # Recode variables
  df_recoded <- recode_data(df_panel)
  message("3. after refusals:   ", nrow(df_recoded))

  df_recoded %>%
    filter(meta_distribution_channel == "longitudinal") %>%
    count(uid4 = str_sub(UID, 4, 4), iv_distribution)

  # Exclude exceptional cases in the longitudinal panel
  df_panel_filtered <- exclude_exceptional_panel_cases(df_recoded)
  message("4. after bot screen: ", nrow(df_panel_filtered))

  # Add scores for timer and comments
  df_score_added <- compute_scores(df_panel_filtered)

  # Select columns
  df_selected <- select_data_columns(df_score_added)

  keep <- complete.cases(
    df_selected %>% select(starts_with(c("iv_", "dv_", "att_")))
  )
  for (v in c("dv_retention", "iv_working_or_studying", "iv_distribution")) {
    print(addmargins(table(df_selected[[v]], !keep, useNA = "ifany")))
    print(round(prop.table(table(!keep, df_selected[[v]]), 1), 4))
  }

  # Exclude rows with missing model variables
  df_filtered <- filter_data(df_selected)

  export_retention_counts(df_filtered, "retention_counts_final")

  write_sav(df_filtered, "dist/data/database.sav")

  return(df_filtered)
}
