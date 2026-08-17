get_config <- function() {
  print("Loading configurations...")

  local({
    source("settings/model_specs.R", local = TRUE)
    source("settings/model_specs_hard.R", local = TRUE)
    list(
      DATA_2018_UID_PATH = Sys.getenv("DATA_2018_UID_PATH"),
      DATA_2021_PATH = Sys.getenv("DATA_2021_PATH"),
      DATA_2023_PATH = Sys.getenv("DATA_2023_PATH"),
      DATA_ZIP_PATH = Sys.getenv("DATA_ZIP_PATH"),
      DATA_RENT_PATH = Sys.getenv("DATA_RENT_PATH"),
      VARIABLES = jsonlite::read_json("settings/variables.json"),
      ICLV_SPECS = model_specs,
      ICLV_SPECS_HARD = model_specs_hard
    )
  })
}
