exclude_exceptional_panel_cases <- function(df) {
  df %>%
    filter(
      !(
        iv_distribution == 3 &
          (
            meta_external_reference %>%
              str_sub(3, 4) %in%
              c("FL", "SL") |
              meta_external_reference %in%
                c("", "R_2V4I63j4EfF6Vx2", "R_3fUEgD6Ui6FmY7u")
          )
      )
    )
}
