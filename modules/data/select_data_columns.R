select_data_columns <- function(df) {
  df_selected <- df %>%
    select(!!!CONFIG$DATA_COLUMNS)

  return(df_selected)
}
