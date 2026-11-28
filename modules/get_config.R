get_config <- function() {
  print("Loading configurations...")

  local({
    source("settings/model_specs.R", local = TRUE)
    source("settings/model_specs_hard.R", local = TRUE)
    source("settings/logit_specs.R", local = TRUE)
    list(
      DATA_2018_UID_PATH = Sys.getenv("DATA_2018_UID_PATH"),
      OLD_DATA_NO_UID_DIR_PATH = Sys.getenv("OLD_DATA_NO_UID_DIR_PATH"),
      OLD_DATA_WITH_UID_DIR_PATH = Sys.getenv("OLD_DATA_WITH_UID_DIR_PATH"),
      DATA_2021_PATH = Sys.getenv("DATA_2021_PATH"),
      DATA_2023_RETAINED_PATH = Sys.getenv("DATA_2023_RETAINED_PATH"),
      DATA_2023_ALL_PATH = Sys.getenv("DATA_2023_ALL_PATH"),
      DATA_ZIP_PATH = Sys.getenv("DATA_ZIP_PATH"),
      DATA_RENT_PATH = Sys.getenv("DATA_RENT_PATH"),
      VARIABLES = jsonlite::read_json("settings/variables.json"),
      ICLV_SPECS = model_specs,
      ICLV_SPECS_HARD = model_specs_hard,
      LOGIT_SPECS = logit_specs
    )
  })
}
