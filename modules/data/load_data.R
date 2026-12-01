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

  if (is.na(CONFIG$DATA_2023_ALL_PATH) || CONFIG$DATA_2023_ALL_PATH == "") {
    stop("DATA_2023_ALL_PATH is not specified")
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

  if (!file.exists(CONFIG$DATA_2023_ALL_PATH)) {
    stop("DATA_2023_ALL_PATH does not exist")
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
      # (stopped by a quota part-way) and gc = 5 (recoded by Qualtrics after
      # completion; shared emails and IPs show most are repeat responses).
      # gc is a character column, so read_sav() returns "" (not NA) for a
      # blank gc. Other channels do not use gc here: every finished
      # convenience and mail-online record has gc = 1, and the longitudinal
      # survey does not set gc = 1 at its normal ending.
      passes_2021_screen = coalesce(
        meta_finished == 1 &
          !(meta_distribution_channel == "opinion_panel" &
            !(trimws(as.character(gc)) %in% "1")),
        FALSE
      ),
      # The finished OP records with gc = 5. They fail the screen above and
      # are used only by sensitivity S5 (Model A with them put back).
      logit_gc5_2021 = coalesce(
        meta_finished == 1 &
          meta_distribution_channel == "opinion_panel" &
          trimws(as.character(gc)) %in% "5",
        FALSE
      ),
      # The finished OP records with a blank gc (stopped by a quota part-way).
      # They fail the screen above; Table 1 gives them their own row.
      logit_gc_blank_2021 = coalesce(
        meta_finished == 1 &
          meta_distribution_channel == "opinion_panel" &
          trimws(as.character(gc)) %in% "",
        FALSE
      )
    )

  # The retained 2023 file (team's dedup applied) and the combined raw
  # longitudinal export
  data_2023 <- read_sav(CONFIG$DATA_2023_RETAINED_PATH)
  data_2023_all <- read_sav(CONFIG$DATA_2023_ALL_PATH)

  # Load the ZIP lookup for geography and ICLV, and the pre-filter 2021
  # emails for logit
  data_zip <- read_csv(
    CONFIG$DATA_ZIP_PATH,
    col_types = cols(ResponseId = col_character(), zip = col_character())
  )
  data_logit_email <- load_logit_email_2021(CONFIG$DATA_ZIP_PATH)
  data_longitudinal_email <- load_longitudinal_email_2021(CONFIG$DATA_ZIP_PATH)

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
      data_logit_email = data_logit_email$entered,
      data_logit_email_text = data_logit_email$text,
      data_longitudinal_email_text = data_longitudinal_email$text,
      data_rent = data_rent
    )
  )
}
