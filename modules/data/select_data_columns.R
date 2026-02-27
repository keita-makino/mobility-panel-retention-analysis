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
      starts_with("att_"),
      -att_10,
      -att_23
    )

  return(df_selected)
}
