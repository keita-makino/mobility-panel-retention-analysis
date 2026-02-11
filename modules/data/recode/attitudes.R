recode_attitudes <- function(df) {
  print("Recoding attitudes variable")

  df_recoded <- df %>%
    mutate(
      across(
        starts_with("a1"), ~ {
          as.numeric(.) %>%
            na_if(-99999) %>%
            scale() %>%
            as.numeric()
        }
      )
    ) %>%
    rename_with(
      ~ paste0("att_", sprintf("%02d", seq_along(.))),
      starts_with("a1")
    )

  return(df_recoded)
}
