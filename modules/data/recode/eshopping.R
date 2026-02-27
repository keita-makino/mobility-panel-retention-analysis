recode_eshopping <- function(df) {
  print("Recoding eshopping variable")

  df_recoded <- df %>%
    mutate(
      iv_online_shopping_non_grocery = case_when(
        is.na(f01a_freq_online_non_grocery_home_2021) ~ 0,
        f01a_freq_online_non_grocery_home_2021 == "o" ~ 0,
        f01a_freq_online_non_grocery_home_2021 == "&lt;1" ~ 0.5,
        f01a_freq_online_non_grocery_home_2021 == "1-2" ~ 1.5,
        f01a_freq_online_non_grocery_home_2021 == "1-3" ~ 2,
        f01a_freq_online_non_grocery_home_2021 == "10-20" ~ 15,
        f01a_freq_online_non_grocery_home_2021 == "2-3" ~ 2.5,
        f01a_freq_online_non_grocery_home_2021 == "2-4" ~ 3,
        f01a_freq_online_non_grocery_home_2021 ==
          "less than once a month" ~ 0.5,
        f01a_freq_online_non_grocery_home_2021 == "Once" ~ 1,
        T ~ f01a_freq_online_non_grocery_home_2021 %>%
          as.numeric() %>%
          pmax(0)
      ) %>%
        log1p(),
      iv_online_shopping_grocery = case_when(
        is.na(f01f_freq_online_grocery_home_2021) ~ 0,
        f01f_freq_online_grocery_home_2021 == "0%" ~ 0,
        f01f_freq_online_grocery_home_2021 == "1-2" ~ 1.5,
        f01f_freq_online_grocery_home_2021 == "None" ~ 0,
        f01f_freq_online_grocery_home_2021 == "O" ~ 0,
        f01f_freq_online_grocery_home_2021 == "no" ~ 0,
        f01f_freq_online_grocery_home_2021 == "Once" ~ 1,
        T ~ f01f_freq_online_grocery_home_2021 %>%
          as.numeric() %>%
          pmax(0)
      ) %>%
        log1p(),
    )

  print_values_with_na(
    df_recoded,
    iv_online_shopping_non_grocery,
    f01a_freq_online_non_grocery_home_2021
  )
  print_values_with_na(
    df_recoded,
    iv_online_shopping_grocery,
    f01f_freq_online_grocery_home_2021
  )

  return(
    df_recoded %>%
      select(
        -f01a_freq_online_non_grocery_home_2021,
        -f01f_freq_online_grocery_home_2021
      )
  )
}
