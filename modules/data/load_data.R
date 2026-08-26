load_data <- function() {
  # Check if the env variables are set
  if (is.na(CONFIG$DATA_2018_UID_PATH) || CONFIG$DATA_2018_UID_PATH == "") {
    stop("DATA_2018_UID_PATH is not specified")
  }

  if (is.na(CONFIG$DATA_2021_PATH) || CONFIG$DATA_2021_PATH == "") {
    stop("DATA_2021_PATH is not specified")
  }

  if (is.na(CONFIG$DATA_2023_PATH) || CONFIG$DATA_2023_PATH == "") {
    stop("DATA_2023_PATH is not specified")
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

  if (!file.exists(CONFIG$DATA_2023_PATH)) {
    stop("DATA_2023_PATH does not exist")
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
    filter(
      meta_finished == 1 &
        !(meta_distribution_channel == "opinion_panel" & is.na(gc))
    )

  message("0. after completion screen: ", nrow(data_2021))

  data_2023 <- read_sav(CONFIG$DATA_2023_PATH)

  # Load zip data
  data_zip <- read_csv(CONFIG$DATA_ZIP_PATH)

  data_rent <- read_csv(CONFIG$DATA_RENT_PATH) %>%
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
      data_zip = data_zip,
      data_rent = data_rent
    )
  )
}
