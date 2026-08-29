create_database <- function() {
  stage_dir <- file.path("dist", "data", "stages")
  dir.create(stage_dir, recursive = TRUE, showWarnings = FALSE)

  save_stage <- function(df, filename) {
    path <- file.path(stage_dir, paste0(filename, ".rds"))
    saveRDS(df, path)
    message("Saved stage data: ", path)
  }

  output_irregular_longitudinal_recode(DATA$data_2021)

  # Filter by California rows
  df_ca <- get_ca_data(DATA$data_2021, DATA$data_zip)
  message("1. after CA filter:  ", nrow(df_ca))
  save_stage(df_ca, "01_after_ca_filter")

  # Determine the analytical sample before sample-dependent recoding.
  df_distribution_filtered <- df_ca %>%
    recode_distribution_channel() %>%
    filter(!is.na(iv_distribution))
  message("2. after distribution filter: ", nrow(df_distribution_filtered))
  save_stage(df_distribution_filtered, "02_after_distribution_filter")

  # Merge 2021 and 2023 data
  df_panel <- get_panel_data(df_distribution_filtered, DATA$data_2023)
  message("3. after 2023 join:  ", nrow(df_panel))
  save_stage(df_panel, "03_after_2023_join")

  # Recode variables
  df_recoded <- recode_data(df_panel)
  message("4. after refusals:   ", nrow(df_recoded))
  save_stage(df_recoded, "04_after_recode")

  # Add scores for timer and comments
  df_score_added <- compute_scores(df_recoded)
  save_stage(df_score_added, "05_after_score_computation")

  # Select columns
  df_selected <- select_data_columns(df_score_added)
  save_stage(df_selected, "06_after_column_selection")

  keep <- complete.cases(
    df_selected %>% select(starts_with(c("iv_", "dv_", "att_")))
  )
  for (v in c("dv_retention", "iv_working_or_studying", "iv_distribution")) {
    print(addmargins(table(df_selected[[v]], !keep, useNA = "ifany")))
    print(round(prop.table(table(!keep, df_selected[[v]]), 1), 4))
  }

  # Exclude rows with missing model variables
  df_filtered <- filter_data(df_selected)
  save_stage(df_filtered, "07_after_missing_filter")

  export_retention_counts(df_filtered, "retention_counts_final")

  write_sav(df_filtered, "dist/data/database.sav")

  return(df_filtered)
}
