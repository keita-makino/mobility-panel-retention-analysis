filter_data <- function(df) {
  df_filtered <- df %>%
    filter(
      # Exclude if any of the iv or dv variables is NA
      !if_any(starts_with(c("iv_", "dv_", "att_")), is.na),
      # Exclude exceptional cases in longitudinal panel
      !(iv_distribution == 3 &
        (meta_external_reference %>%
          str_sub(3, 4) %in%
          c("FL", "SL") |
          meta_external_reference %in%
            c("", "R_2V4I63j4EfF6Vx2", "R_3fUEgD6Ui6FmY7u"))),
    ) %>%
    mutate(dv_retention = dv_retention - 1)

  return(df_filtered)
}
