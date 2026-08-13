select_data_columns <- function(df) {
  df_selected <- df %>%
    select(
      meta_response_id,
      iv_age,
      iv_gender,
      iv_income,
      iv_education,
      iv_neighborhood,
      iv_children,
      iv_distribution,
      iv_commute_frequency,
      iv_remote_work_frequency,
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
      en03_comment,
      starts_with("att_"),
      starts_with("eng_")
    )

  return(df_selected)
}
