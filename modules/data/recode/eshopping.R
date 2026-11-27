recode_eshopping <- function(df) {
  print("Recoding eshopping variable")

  df_recoded <- df %>%
    mutate(
      non_grocery = case_when(
        is.na(f01a_freq_online_non_grocery_home_2021) ~ 0,
        f01a_freq_online_non_grocery_home_2021 == "o" ~ 0,
        f01a_freq_online_non_grocery_home_2021 == "&lt;1" ~ 0.5,
        f01a_freq_online_non_grocery_home_2021 == "1-2" ~ 1.5,
        f01a_freq_online_non_grocery_home_2021 == "1-3" ~ 2,
        f01a_freq_online_non_grocery_home_2021 == "10-15" ~ 12.5,
        f01a_freq_online_non_grocery_home_2021 == "10-20" ~ 15,
        f01a_freq_online_non_grocery_home_2021 == "`15" ~ 15,
        f01a_freq_online_non_grocery_home_2021 == "2 a month" ~ 2,
        f01a_freq_online_non_grocery_home_2021 == "2-3" ~ 2.5,
        f01a_freq_online_non_grocery_home_2021 == "2-4" ~ 3,
        f01a_freq_online_non_grocery_home_2021 == "3-4" ~ 3.5,
        f01a_freq_online_non_grocery_home_2021 == "3-5" ~ 4,
        f01a_freq_online_non_grocery_home_2021 == "4-5" ~ 4.5,
        f01a_freq_online_non_grocery_home_2021 ==
          "less than once a month" ~ 0.5,
        f01a_freq_online_non_grocery_home_2021 == "Once" ~ 1,
        T ~ f01a_freq_online_non_grocery_home_2021 %>%
          as.numeric()
      ),
      iv_online_shopping_non_grocery = case_when(
        non_grocery <= 0 ~ 1,
        non_grocery <= 4 ~ 2,
        non_grocery <= 30 ~ 3,
        TRUE ~ NA_real_
      ) %>%
        labelled(
          labels = c(
            "None" = 1,
            "4 times or less" = 2,
            "More than 4 times" = 3
          )
        ),
      grocery = case_when(
        is.na(f01f_freq_online_grocery_home_2021) ~ 0,
        f01f_freq_online_grocery_home_2021 == "0%" ~ 0,
        f01f_freq_online_grocery_home_2021 == "0-7" ~ 3.5,
        f01f_freq_online_grocery_home_2021 == "1-2" ~ 1.5,
        f01f_freq_online_grocery_home_2021 == "None" ~ 0,
        f01f_freq_online_grocery_home_2021 == "O" ~ 0,
        f01f_freq_online_grocery_home_2021 == "no" ~ 0,
        f01f_freq_online_grocery_home_2021 == "Once" ~ 1,
        T ~ f01f_freq_online_grocery_home_2021 %>%
          as.numeric()
      ),
      iv_online_shopping_grocery = case_when(
        grocery <= 0 ~ 1,
        grocery <= 4 ~ 2,
        grocery <= 30 ~ 3,
        TRUE ~ NA_real_
      ) %>%
        labelled(
          labels = c(
            "None" = 1,
            "4 times or less" = 2,
            "More than 4 times" = 3
          )
        ),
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
