get_ca_data <- function(df, df_zip, keep_all = FALSE) {
  ca_zip <- zip_code_db %>%
    filter(state == "CA") %>%
    select(zipcode)

  data_ca <- df %>%
    left_join(
      df_zip %>%
        filter(!is.na(ResponseId), nzchar(trimws(ResponseId))) %>%
        mutate(email_lookup_matched = TRUE),
      by = c("meta_response_id" = "ResponseId"), na_matches = "never"
    ) %>%
    mutate(
      email_lookup_matched = coalesce(email_lookup_matched, FALSE),
      zip = case_when(
        grepl("^\\d{5}(-\\d{4})?$", zip) ~ zip,
        TRUE ~ "00000"
      )
    ) %>%
    mutate(
      is_ca = case_when(
        (zip %>%
          normalize_zip()) %in%
          ca_zip$zipcode ~ T,
        TRUE ~ F
      ),
      # Separate a valid ZIP outside California from a ZIP that is missing,
      # malformed or not a US ZIP. `is_ca` treats both as FALSE.
      zip_status_2021 = case_when(
        is_ca ~ "CA",
        normalize_zip(zip) %in% zip_code_db$zipcode ~ "Outside CA",
        TRUE ~ "Unknown"
      )
    )

  if (!keep_all) {
    data_ca <- data_ca %>% filter(is_ca)
  }

  return(data_ca)
}
