get_panel_data <- function(df_2021, df_2023) {
  panel_data <- df_2021 %>%
    left_join(
      df_2023 %>%
        select(
          ExternalReference
        ),
      by = c("UID" = "ExternalReference"),
      keep = TRUE
    )

  return(panel_data)
}
