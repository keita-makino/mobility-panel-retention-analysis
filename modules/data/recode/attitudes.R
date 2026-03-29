recode_attitudes <- function(df) {
  print("Recoding attitudes variable")

  names = df %>%
    select(starts_with("a1")) %>%
    names()

  df_recoded = df
  index = 1

  for (name in names) {
    if (name %>% str_detect("trap")) {
      print(paste("Skipping", name, "as it is a trap question."))
    } else {
      new_var_name = paste0("att_", sprintf("%02d", index))
      print(paste("Recoding", name, "to", new_var_name))

      df_recoded = df_recoded %>%
        mutate(
          !!sym(name) := case_when(
            as.numeric(!!sym(name)) == 6 ~ 3,
            as.numeric(!!sym(name)) == 7 ~ 4,
            as.numeric(!!sym(name)) == 8 ~ 5,
            TRUE ~ as.numeric(!!sym(name))
          )
        ) %>%
        mutate(
          !!sym(new_var_name) := case_when(
            !!sym(name) > 0 & !!sym(name) < 6 ~ !!sym(
              name
            ),
            TRUE ~ NA_real_
          )
        )

      print_values_with_na(df_recoded, !!sym(new_var_name), !!sym(name))
    }
    index = index + 1
  }

  return(df_recoded)
}
