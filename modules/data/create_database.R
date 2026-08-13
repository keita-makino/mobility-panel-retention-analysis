create_database <- function() {
  # Filter by California rows
  df_ca <- get_ca_data(DATA$data_2021, DATA$data_zip)

  # Merge 2021 and 2023 data
  df_panel <- get_panel_data(df_ca, DATA$data_2023)

  # Recode variables
  df_recoded <- recode_data(df_panel)

  # Filter data
  df_filtered <- filter_data(df_recoded)

  # Add scores for timer and comments
  df_score_added <- compute_scores(df_filtered)

  # Select columns
  df_selected <- select_data_columns(df_score_added)

  export_retention_counts(df_selected, "retention_counts_final")

  write_sav(df_selected, "dist/data/database.sav")

  return(df_selected)
}
