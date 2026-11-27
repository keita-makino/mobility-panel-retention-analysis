load_data <- function() {
  # Check if the env variables are set
  if (is.na(CONFIG$DATA_2018_UID_PATH) || CONFIG$DATA_2018_UID_PATH == "") {
    stop("DATA_2018_UID_PATH is not specified")
  }

  if (is.na(CONFIG$DATA_2021_PATH) || CONFIG$DATA_2021_PATH == "") {
    stop("DATA_2021_PATH is not specified")
  }

  if (is.na(CONFIG$DATA_2023_RETAINED_PATH) || CONFIG$DATA_2023_RETAINED_PATH == "") {
    stop("DATA_2023_RETAINED_PATH is not specified")
  }

  if (is.na(CONFIG$DATA_ZIP_PATH) || CONFIG$DATA_ZIP_PATH == "") {
    stop("DATA_ZIP_PATH is not specified")
  }

  if (is.na(CONFIG$DATA_RENT_PATH) || CONFIG$DATA_RENT_PATH == "") {
    stop("DATA_RENT_PATH is not specified")
  }

  # Check if the file path exists
  if (!file.exists(CONFIG$DATA_2018_UID_PATH)) {
    stop("DATA_2018_UID_PATH does not exist")
  }

  if (!file.exists(CONFIG$DATA_2021_PATH)) {
    stop("DATA_2021_PATH does not exist")
  }

  if (!file.exists(CONFIG$DATA_2023_RETAINED_PATH)) {
    stop("DATA_2023_RETAINED_PATH does not exist")
  }

  if (!file.exists(CONFIG$DATA_ZIP_PATH)) {
    stop("DATA_ZIP_PATH does not exist")
  }

  if (!file.exists(CONFIG$DATA_RENT_PATH)) {
    stop("DATA_RENT_PATH does not exist")
  }

  print("Loading data...")

  # Load main data
  data_2018_uid <- read_csv(CONFIG$DATA_2018_UID_PATH) %>%
    select(UID, UID_OLD)
  data_2021 <- read_sav(CONFIG$DATA_2021_PATH) %>%
    mutate(
      # OP records count only as a valid complete (gc = 1, the code the OP
      # survey sets at its valid-complete ending). This drops a blank gc
      # (stopped by a quota part-way) and gc = 5 (set after completion,
      # probably a panel rejection). gc is a character column, so read_sav()
      # returns "" (not NA) for a blank gc. Other channels do not use gc here:
      # every finished convenience and mail-online record has gc = 1, and the
      # longitudinal survey does not set gc = 1 at its normal ending.
      passes_2021_screen = coalesce(
        meta_finished == 1 &
          !(meta_distribution_channel == "opinion_panel" &
              !(trimws(as.character(gc)) %in% "1")),
        FALSE
      )
    )

  data_2023 <- read_sav(CONFIG$DATA_2023_RETAINED_PATH)
  if (!file.exists(CONFIG$DATA_2023_ALL_PATH)) {
    stop("DATA_2023_ALL_PATH must point to the combined longitudinal export.")
  }
  data_2023_all <- read_sav(CONFIG$DATA_2023_ALL_PATH)

  # Load the ZIP lookup for geography and ICLV, and the pre-filter email
  # indicators for logit.
  data_zip <- read_csv(CONFIG$DATA_ZIP_PATH,
                       col_types = cols(ResponseId = col_character(), zip = col_character()))
  data_logit_email <- load_logit_email_2021(CONFIG$DATA_ZIP_PATH)
  # Normalized 2021 email text, used only in memory to flag respondents who
  # answered 2023 under another ID. It is never joined into the database.
  data_logit_email_text <- load_logit_email_text_2021(CONFIG$DATA_ZIP_PATH)

  data_rent <- read_csv(CONFIG$DATA_RENT_PATH, col_types = cols(B25064_001E = col_character())) %>%
    select(
      zip = GEO_ID,
      median_gross_rent = B25064_001E
    ) %>%
    mutate(
      median_gross_rent = case_when(
        median_gross_rent == "3,500+" ~ "4000",
        is.na(median_gross_rent) | median_gross_rent == "-" ~ NA,
        TRUE ~ median_gross_rent
      )
    ) %>%
    mutate(
      zip = zip %>% str_sub(10, 14),
      median_gross_rent = median_gross_rent %>% as.numeric()
    )

  return(
    list(
      data_2018_uid = data_2018_uid,
      data_2021 = data_2021,
      data_2023 = data_2023,
      data_2023_all = data_2023_all,
      data_zip = data_zip,
      data_logit_email = data_logit_email,
      data_logit_email_text = data_logit_email_text,
      data_rent = data_rent
    )
  )
}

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

  email_lookup <- map2(files, email_columns, function(path, email_column) {
    read_sav(path, col_select = all_of(c("ResponseId", email_column))) %>%
      transmute(
        ResponseId = as.character(ResponseId),
        logit_email_entered_2021 = !is.na(.data[[email_column]]) &
          nzchar(trimws(.data[[email_column]]))
      )
  }) %>%
    bind_rows() %>%
    filter(!is.na(ResponseId), nzchar(trimws(ResponseId))) %>%
    group_by(ResponseId) %>%
    summarise(
      # Conflicting records leave email presence unknown.
      logit_email_entered_2021 = case_when(
        all(logit_email_entered_2021) ~ TRUE,
        !any(logit_email_entered_2021) ~ FALSE,
        TRUE ~ NA
      ),
      .groups = "drop"
    )

  return(email_lookup)
}

# Lower case with all whitespace removed; blanks become NA.
logit_normalize_email <- function(x) {
  x <- tolower(gsub("[[:space:]]", "", as.character(x)))
  x[is.na(x) | !nzchar(x)] <- NA_character_
  x
}

# One row per 2021 response and distinct normalized email, from the same
# channel SAVs as load_logit_email_2021(). Keep this out of the database.
load_logit_email_text_2021 <- function(zip_path) {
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

  map2(files, email_columns, function(path, email_column) {
    read_sav(path, col_select = all_of(c("ResponseId", email_column))) %>%
      transmute(
        ResponseId = as.character(ResponseId),
        email = logit_normalize_email(.data[[email_column]])
      )
  }) %>%
    bind_rows() %>%
    filter(!is.na(ResponseId), nzchar(trimws(ResponseId)), !is.na(email)) %>%
    distinct()
}
