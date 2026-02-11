get_ca_data <- function(df, df_zip) {
  ca_zip <- zip_code_db %>%
    filter(state == "CA") %>%
    select(zipcode)

  data_ca <- df %>%
    left_join(
      df_zip,
      by = c("meta_response_id" = "ResponseId")
    ) %>%
    mutate(
      zip = case_when(
        grepl("^\\d{5}(-\\d{4})?$", zip) ~ zip,
        TRUE ~ "00000"
      )
    ) %>%
    mutate(
      is_ca = case_when(
        (zip %>%
          normalize_zip()) %in%
          ca_zip$zip ~ T,
        TRUE ~ F
      )
    ) %>%
    filter(is_ca)

  return(data_ca)
}
