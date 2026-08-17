create_database <- function() {
  # Filter by California rows
  df_ca <- get_ca_data(DATA$data_2021, DATA$data_zip)

  # Merge 2021 and 2023 data
  df_panel <- get_panel_data(df_ca, DATA$data_2023)

  # Recode variables
  df_recoded <- recode_data(df_panel)

  # Exclude exceptional cases in the longitudinal panel
  df_panel_filtered <- exclude_exceptional_panel_cases(df_recoded)

  # Add scores for timer and comments
  df_score_added <- compute_scores(df_panel_filtered)

  # Select columns
  df_selected <- select_data_columns(df_score_added)

  # Exclude rows with missing model variables
  df_filtered <- filter_data(df_selected)

  export_retention_counts(df_filtered, "retention_counts_final")

  write_sav(df_filtered, "dist/data/database.sav")

  return(df_filtered)
}
