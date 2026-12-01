# Builds dist/data/database.sav with one row per 2021 record: the logit
# columns for every record and the ICLV columns where eligible_iclv is TRUE.
# Messages, warnings and printed tables go to a log in dist/logs.
create_database <- function(data = DATA) {
  started <- format(Sys.time(), "%Y-%m-%d_%H-%M-%S")
  log_dir <- file.path("dist", "logs")
  dir.create(log_dir, recursive = TRUE, showWarnings = FALSE)
  log_path <- tempfile(paste0(started, "_create_database_"), log_dir, ".log")
  log_file <- file(log_path, open = "wt", encoding = "UTF-8")
  on.exit(close(log_file))

  message("Creating database. Log: ", log_path)
  sink(log_file)
  on.exit(sink(), add = TRUE, after = FALSE)
  database <- withCallingHandlers(
    build_database(data),
    message = function(m) {
      cat(conditionMessage(m), file = log_file)
      tryInvokeRestart("muffleMessage")
    },
    warning = function(w) writeLines(paste("Warning:", conditionMessage(w)), log_file),
    error = function(e) writeLines(paste("Error:", conditionMessage(e)), log_file)
  )
  message("Database created.")

  return(database)
}

build_database <- function(data) {
  stage_dir <- file.path("dist", "data", "stages")
  dir.create(stage_dir, recursive = TRUE, showWarnings = FALSE)

  save_stage <- function(df, filename) {
    path <- file.path(stage_dir, paste0(filename, ".rds"))
    saveRDS(df %>% select(-any_of(".database_row")), path)
    message("Saved stage data: ", path)
  }

  # All 2021 records, with the ZIP lookup. .database_row keeps their order.
  df_2021 <- data$data_2021 %>% mutate(.database_row = row_number())
  df_with_zip <- get_ca_data(df_2021, data$data_zip, keep_all = TRUE)
  if (!identical(df_with_zip$.database_row, df_2021$.database_row)) {
    stop("ZIP lookup changed the number or order of 2021 rows.", call. = FALSE)
  }

  # Logit population, before the logit recodes
  df_logit_panel <- create_logit_panel(df_with_zip, data)

  # ICLV sample: compute the existing ICLV columns using the original sample
  # at each stage.
  df_completed <- df_with_zip %>%
    filter(passes_2021_screen) %>%
    select(-passes_2021_screen, -logit_gc5_2021, -logit_gc_blank_2021)
  output_irregular_longitudinal_recode(df_completed)
  df_ca <- df_completed %>% filter(is_ca)
  message("1. after CA filter:  ", nrow(df_ca))

  # The ICLV also drops the A3d cases: they answered 2023 under another ID, so
  # their 2023 outcome is misread. A3c (OP PID) needs no step here: without a
  # 2021 email they are already Refused. Applied before sample-dependent
  # recoding such as the rent imputation.
  a3d_rows <- df_logit_panel$.database_row[
    df_logit_panel$logit_exclusion %in% c("2023 duplicate", "2023 email match")
  ]
  df_ca <- df_ca %>% filter(!.database_row %in% a3d_rows)
  message("1b. after A3d exclusion: ", nrow(df_ca))

  # The same for longitudinal respondents (row 3 of the Chapter 3 flow
  # table): the A3d rule of flag_flow_exclusions(), which leaves out its
  # kept-side part for them (the team's 2023 dedup keeps the earlier
  # response, and the longitudinal survey launched first).
  df_flow_panel <- df_logit_panel %>%
    flag_flow_exclusions(
      data$data_2023,
      data$data_2023_all,
      bind_rows(data$data_logit_email_text, data$data_longitudinal_email_text)
    )
  longitudinal_a3d_rows <- df_flow_panel$.database_row[
    df_flow_panel$meta_distribution_channel %in% "longitudinal" &
      df_flow_panel$flow_exclusion %in% c("2023 duplicate", "2023 email match")
  ]
  df_ca <- df_ca %>% filter(!.database_row %in% longitudinal_a3d_rows)
  message("1c. after longitudinal A3d exclusion: ", nrow(df_ca))
  save_stage(df_ca, "01_after_ca_filter")

  # Determine the analytical sample before sample-dependent recoding.
  df_distribution_filtered <- df_ca %>%
    recode_distribution_channel(data$data_2018_uid) %>%
    filter(!is.na(iv_distribution))
  message("2. after distribution filter: ", nrow(df_distribution_filtered))
  save_stage(df_distribution_filtered, "02_after_distribution_filter")

  # Merge 2021 and 2023 data
  df_panel <- get_panel_data(df_distribution_filtered, data$data_2023)
  message("3. after 2023 join:  ", nrow(df_panel))
  save_stage(df_panel, "03_after_2023_join")

  # Recode the shared controls once on all 2021 records, so the logit and
  # the ICLV get the same values. The missing-value diagnostics use the ICLV
  # rows, as before.
  df_common <- recode_shared_controls(
    df_with_zip,
    diagnostic_rows = match(df_panel$.database_row, df_with_zip$.database_row)
  )
  recoded_columns <- setdiff(names(df_common), names(df_with_zip))
  source_columns <- setdiff(names(df_with_zip), names(df_common))
  df_common <- df_common %>% select(.database_row, all_of(recoded_columns))

  # Logit recodes
  df_logit <- df_logit_panel %>%
    left_join(df_common, by = ".database_row") %>%
    recode_logit_data(data$data_rent) %>%
    select_logit_columns(recoded_columns)

  # Recode variables
  df_recoded <- df_panel %>%
    select(-all_of(source_columns)) %>%
    left_join(df_common, by = ".database_row") %>%
    recode_data(data$data_rent, shared_controls_recoded = TRUE)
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

  # Flag rows with missing model variables
  df_iclv <- filter_data(df_selected, keep_all = TRUE)
  df_filtered <- df_iclv %>%
    filter(eligible_iclv) %>%
    select(-eligible_iclv)
  save_stage(df_filtered, "07_after_missing_filter")

  export_retention_counts(df_filtered, "retention_counts_final")

  # One row per 2021 record: logit columns, then the ICLV columns.
  database <- df_logit %>%
    left_join(
      df_iclv %>% select(-meta_response_id, -any_of(recoded_columns)),
      by = ".database_row"
    ) %>%
    mutate(eligible_iclv = coalesce(eligible_iclv, FALSE))
  if (!identical(database$.database_row, df_2021$.database_row)) {
    stop("Database generation changed the number or order of 2021 rows.", call. = FALSE)
  }
  database <- database %>% select(-.database_row)

  # SPSS stores missing strings as blanks. Mark blanks as missing so the
  # unresolved classifications survive a read_sav() round trip.
  database %>%
    mutate(
      across(
        c(
          status_2023, status_2023_issue, screening_reason_2023,
          logit_exclusion, logit_exclusion_s5
        ),
        ~ haven::labelled_spss(.x, na_values = "")
      )
    ) %>%
    write_sav("dist/data/database.sav")

  return(database)
}
