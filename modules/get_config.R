get_config <- function() {
  print("Loading configurations...")

  list(
    DATA_2021_PATH = Sys.getenv("DATA_2021_PATH"),
    DATA_2023_PATH = Sys.getenv("DATA_2023_PATH"),
    DATA_ZIP_PATH = Sys.getenv("DATA_ZIP_PATH"),
    DATA_RENT_PATH = Sys.getenv("DATA_RENT_PATH"),
    DATA_COLUMNS = rlang::exprs(
      meta_response_id,
      iv_age,
      iv_gender,
      iv_income,
      iv_education,
      iv_neighborhood,
      iv_distribution,
      iv_work_status,
      iv_ldt,
      iv_ridehailing,
      iv_leisure_bus,
      iv_leisure_rail,
      iv_online_shopping_non_grocery,
      iv_online_shopping_grocery,
      iv_walk_days,
      iv_bike_days,
      dv_retention,
      starts_with("att_")
    )
  )
}
