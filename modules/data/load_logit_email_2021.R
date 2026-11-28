# The 2021 email item of each first-time channel, read from the channel SAVs
# beside DATA_ZIP_PATH (before the ZIP filter). Returns
#   entered: whether a response entered an email; conflicting records for
#            one ResponseId leave it unknown (NA).
#   text:    one row per response and distinct normalized email. Used only
#            in memory to flag respondents who answered 2023 under another
#            ID; it is never joined into the database.
load_logit_email_2021 <- function(zip_path) {
  email_columns <- c(
    "2021_o_zip.sav" = "EN01_OP_1",
    "2021_c_zip.sav" = "EN01_MO_CV_1_2",
    "2021_m_zip.sav" = "EN01_MO_CV_1_2"
  )
  files <- file.path(dirname(zip_path), names(email_columns))
  missing_files <- !file.exists(files)
  if (any(missing_files)) {
    stop(
      "Missing 2021 logit email SAVs beside DATA_ZIP_PATH: ",
      paste(names(email_columns)[missing_files], collapse = ", "),
      call. = FALSE
    )
  }

  emails <- map2(files, email_columns, function(path, email_column) {
    read_sav(path, col_select = all_of(c("ResponseId", email_column))) %>%
      transmute(
        ResponseId = as.character(ResponseId),
        email = as.character(.data[[email_column]])
      )
  }) %>%
    bind_rows() %>%
    filter(!is.na(ResponseId), nzchar(trimws(ResponseId)))

  email_entered <- emails %>%
    mutate(logit_email_entered_2021 = !is.na(email) & nzchar(trimws(email))) %>%
    group_by(ResponseId) %>%
    summarise(
      logit_email_entered_2021 = case_when(
        all(logit_email_entered_2021) ~ TRUE,
        !any(logit_email_entered_2021) ~ FALSE,
        TRUE ~ NA
      ),
      .groups = "drop"
    )

  email_text <- emails %>%
    transmute(ResponseId, email = normalize_email(email)) %>%
    filter(!is.na(email)) %>%
    distinct()

  return(list(entered = email_entered, text = email_text))
}
