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
  database
}

logit_sample_eligibility <- function(passes_2021_screen, logit_first_time, is_ca,
                                     logit_exclusion = NA_character_) {
  # The committee's population is California first-timers (2026-11-25) minus
  # the A3c/A3d exclusions in flag_logit_exclusions() (2026-11-26). Without
  # `logit_exclusion` this gives the population before those exclusions.
  california_only <- TRUE
  # A saved database stores a missing exclusion as a blank string.
  excluded <- !is.na(logit_exclusion) & nzchar(as.character(logit_exclusion))
  passes_2021_screen & logit_first_time & (!california_only | is_ca) & !excluded
}

build_database <- function(data) {
  stage_dir <- file.path("dist", "data", "stages")
  dir.create(stage_dir, recursive = TRUE, showWarnings = FALSE)

  save_stage <- function(df, filename) {
    path <- file.path(stage_dir, paste0(filename, ".rds"))
    saveRDS(df %>% select(-any_of(".database_row")), path)
    message("Saved stage data: ", path)
  }

  df_2021 <- data$data_2021 %>% mutate(.database_row = row_number())
  df_with_zip <- get_ca_data(df_2021, data$data_zip, keep_all = TRUE)
  if (!identical(df_with_zip$.database_row, df_2021$.database_row)) {
    stop("ZIP lookup changed the number or order of 2021 rows.", call. = FALSE)
  }

  df_logit_panel <- df_with_zip
  if (!is.null(data$data_logit_email)) {
    df_logit_panel <- df_logit_panel %>%
      left_join(
        data$data_logit_email,
        by = c("meta_response_id" = "ResponseId"),
        na_matches = "never",
        relationship = "many-to-one"
      )
  }
  df_logit_panel <- df_logit_panel %>%
    join_status_2023(data$data_2023, data$data_2023_all) %>%
    # The 2021 opt-out item is a checkbox; an unchecked (blank) box means consent.
    recode_logit_disposition(starts_observable = TRUE, missing_opt_out_is_no = TRUE) %>%
    flag_logit_exclusions(data$data_2023, data$data_2023_all, data$data_logit_email_text) %>%
    mutate(
      eligible_logit = logit_sample_eligibility(passes_2021_screen, logit_first_time, is_ca, logit_exclusion)
    ) %>%
    assign_status_2023()

  # Compute the existing ICLV columns using the original sample at each stage.
  df_completed <- df_with_zip %>% filter(passes_2021_screen) %>% select(-passes_2021_screen)
  output_irregular_longitudinal_recode(df_completed)
  df_ca <- df_completed %>% filter(is_ca)
  message("1. after CA filter:  ", nrow(df_ca))
  # The ICLV also drops the A3d cases (answered 2023 under another ID, so
  # their 2023 outcome is misread; user decision 2026-11-27). A3c (OP PID)
  # needs no step here: without a 2021 email they are already Refused.
  # Applied before sample-dependent recoding such as the rent imputation.
  a3d_rows <- df_logit_panel$.database_row[
    df_logit_panel$logit_exclusion %in% c("2023 duplicate", "2023 email match")
  ]
  df_ca <- df_ca %>% filter(!.database_row %in% a3d_rows)
  message("1b. after A3d exclusion: ", nrow(df_ca))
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

  # Recode shared controls once, with missing-value diagnostics on the original ICLV rows.
  df_common <- recode_shared_controls(
    df_with_zip, diagnostic_rows = match(df_panel$.database_row, df_with_zip$.database_row)
  )
  recoded_columns <- setdiff(names(df_common), names(df_with_zip))
  source_columns <- setdiff(names(df_with_zip), names(df_common))
  df_common <- df_common %>% select(.database_row, all_of(recoded_columns))

  df_logit <- df_logit_panel %>%
    left_join(df_common, by = ".database_row")
  # User decision (2026-11-27): a California ZIP without a rent takes the
  # median ZIP rent of the logit population, so only a missing income band
  # sets logit_income_missing.
  logit_rent_fallback <- logit_median_rent(filter(df_logit, eligible_logit %in% TRUE), data$data_rent)
  message("Logit rent fallback (median monthly ZIP rent of the logit population): ", logit_rent_fallback)
  df_logit <- df_logit %>%
    recode_logit_income(data$data_rent, rent_fallback = logit_rent_fallback) %>%
    recode_logit_survey_travel() %>%
    select(
      .database_row, meta_response_id, passes_2021_screen, is_ca, zip_status_2021,
      all_of(recoded_columns), eligible_logit, starts_with("logit_"),
      status_2023, status_2023_issue, email_lookup_matched, retained_2023, is_ca_2023, raw_matched_2023,
      raw_reached_2023, gc_pass_2023, ineligible_2023, screened_out_2023, screening_reason_2023,
      attempt_conflict_2023,
      matched_2023, started_2023, reached_2023, passed_screens_2023, returned_2023,
      D1, D2, C, D3, D3_mismatch, D3_response_exception, D4, D5, R, R_all
    )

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

  df_iclv <- filter_data(df_selected, keep_all = TRUE)
  df_filtered <- df_iclv %>% filter(eligible_iclv) %>% select(-eligible_iclv)
  save_stage(df_filtered, "07_after_missing_filter")

  export_retention_counts(df_filtered, "retention_counts_final")

  database <- df_logit %>%
    left_join(df_iclv %>% select(-meta_response_id, -any_of(recoded_columns)), by = ".database_row") %>%
    mutate(eligible_iclv = coalesce(eligible_iclv, FALSE))
  if (!identical(database$.database_row, df_2021$.database_row)) {
    stop("Database generation changed the number or order of 2021 rows.", call. = FALSE)
  }
  database <- database %>% select(-.database_row)
  # SPSS stores missing strings as blanks. Mark blanks as missing so the
  # unresolved classifications survive a read_sav() round trip.
  database %>%
    mutate(across(c(status_2023, status_2023_issue, screening_reason_2023, logit_exclusion),
                  ~ haven::labelled_spss(.x, na_values = ""))) %>%
    write_sav("dist/data/database.sav")

  return(database)
}
