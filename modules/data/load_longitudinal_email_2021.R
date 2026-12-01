# The 2021 email item of the longitudinal survey (EN01-MO-CV-1_L, the gift-card
# contact shown when `version` is "l"), read from the channel SAV beside
# DATA_ZIP_PATH, in the shape of load_logit_email_2021(). Returns
#   entered: whether a response entered an email; conflicting records for
#            one ResponseId leave it unknown (NA).
#   text:    one row per response and distinct normalized email. Used only
#            in memory to flag respondents who answered 2023 under another
#            ID; it is never joined into the database.
load_longitudinal_email_2021 <- function(zip_path) {
  path <- file.path(dirname(zip_path), "2021_l_zip.sav")
  if (!file.exists(path)) {
    stop("Missing 2021 longitudinal email SAV beside DATA_ZIP_PATH: 2021_l_zip.sav", call. = FALSE)
  }

  emails <- read_sav(path, col_select = all_of(c("ResponseId", "EN01_MO_CV_1_L_2"))) %>%
    transmute(
      ResponseId = as.character(ResponseId),
      email = as.character(EN01_MO_CV_1_L_2)
    ) %>%
    filter(!is.na(ResponseId), nzchar(trimws(ResponseId)))

  email_entered <- emails %>%
    mutate(email_entered_2021 = !is.na(email) & nzchar(trimws(email))) %>%
    group_by(ResponseId) %>%
    summarise(
      email_entered_2021 = case_when(
        all(email_entered_2021) ~ TRUE,
        !any(email_entered_2021) ~ FALSE,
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
