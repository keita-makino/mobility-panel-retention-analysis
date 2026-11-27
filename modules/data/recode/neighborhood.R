recode_neighborhood <- function(df, diagnostic_rows = seq_len(nrow(df))) {
  print("Recoding neighborhood variable")

  df_recoded <- df %>%
    mutate(
      iv_neighborhood = case_when(
        d03_neighborhood_type == 1 ~ 1,
        d03_neighborhood_type == 2 ~ 2,
        d03_neighborhood_type == 3 | d03_neighborhood_type == 4 ~ 3
      ) %>%
        labelled(
          labels = c(
            "Urban" = 1,
            "Suburban" = 2,
            "Town/Rural" = 3
          )
        )
    )

  if (!is.null(diagnostic_rows)) {
    print_values_with_na(df_recoded[diagnostic_rows, ], iv_neighborhood, d03_neighborhood_type)
  }

  return(df_recoded %>% select(-d03_neighborhood_type))
}
