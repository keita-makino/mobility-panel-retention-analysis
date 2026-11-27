select_data_columns <- function(df) {
  model_variables <- get_variable_names_by_roles(
    c(
      "dv",
      "fixed_ivs",
      "flex_ivs",
      "attitudinal_indicators",
      "engagement_indicators",
      "interaction_main",
      "interaction_prod",
      "structural_ivs"
    ),
    model_specs = CONFIG$ICLV_SPECS_HARD
  ) %>%
    unique()

  df_selected <- df %>%
    select(
      meta_response_id,
      any_of(".database_row"),
      all_of(model_variables),
      # en03_comment,
    )

  return(df_selected)
}
