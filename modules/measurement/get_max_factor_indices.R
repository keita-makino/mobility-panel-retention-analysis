get_max_factor_indices <- function() {
  read_csv(
    file.path(
      "dist",
      "factor",
      paste0(
        CONFIG$ICLV_SPECS$factor_analysis$type,
        "_",
        CONFIG$ICLV_SPECS$factor_analysis$n_factors,
        "_loadings.csv"
      )
    )
  ) %>%
    filter(label %>% str_detect("att_")) %>%
    mutate(row_index = label %>% str_extract("\\d+")) %>%
    select(row_index, max_factor_index)
}
