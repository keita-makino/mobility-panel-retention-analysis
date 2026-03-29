get_panel_data <- function(df_2021, df_2023) {
  panel_data <- df_2021 %>%
    left_join(
      df_2023 %>%
        select(
          ExternalReference,
          E07_1_1_1_2023 = E07_1_1_1,
          E07_1_2_1_2023 = E07_1_2_1,
          E07_1_3_1_2023 = E07_1_3_1,
          E07_1_4_1_2023 = E07_1_4_1,
          E07_2_2_1_2023 = E07_2_2_1,
          E07_2_3_1_2023 = E07_2_3_1,
          E07_2_4_1_2023 = E07_2_4_1,
          E8_1_2023 = E8_1,
          E8_1_1_TEXT_2023 = E8_1_1_TEXT,
          E8_2_2023 = E8_2,
          E8_2_0_TEXT_2023 = E8_2_0_TEXT,
        ),
      by = c("UID" = "ExternalReference"),
      keep = TRUE
    )

  return(panel_data)
}
