recode_retention <- function(df) {
  print("Recoding retention variable")

  df_recoded <- df %>%
    mutate(
      dv_retention = case_when(
        en02_future_recruitment_dv == 1 | is.na(email) ~ 1,
        is.na(ExternalReference) ~ 2,
        !is.na(ExternalReference) ~ 3
      ) %>%
        labelled(
          labels = c(
            "Refused" = 1,
            "Not participated" = 2,
            "Participated" = 3
          )
        )
    )

  print_values_with_na(
    df_recoded,
    dv_retention,
    c(en02_future_recruitment_dv, ExternalReference, email)
  )

  export_retention_counts(df_recoded, "retention_counts_raw")
  export_retention_by_dataset(df_recoded, "retention_by_dataset")

  df_recoded = df_recoded %>%
    filter(dv_retention != 1) %>%
    mutate(dv_retention = dv_retention - 1)

  return(df_recoded)
}

export_retention_counts <- function(df, filename) {
  df %>%
    group_by(dv_retention, iv_distribution) %>%
    summarise(count = n()) %>%
    ungroup() %>%
    write_csv(file.path("dist", "recode", paste0(filename, ".csv")))
}

# Cross-tabulate the 3-level retention status by subsample for the paper's
# summary table (Table 1). Longitudinal respondents are split by the 4th
# character of UID: "O" = opinion panel, "C" = convenience, "L" = letter (mail).
export_retention_by_dataset <- function(df, filename) {
  dataset_levels <- c(
    "opinion",
    "convenience",
    "mail",
    "longitudinal-opinion",
    "longitudinal-convenience",
    "longitudinal-mail",
    "unknown"
  )

  wide <- df %>%
    mutate(
      dataset = case_when(
        meta_distribution_channel == "opinion_panel" ~ "opinion",
        meta_distribution_channel == "convenience" ~ "convenience",
        meta_distribution_channel == "mail_online" ~ "mail",
        meta_distribution_channel == "longitudinal" &
          str_sub(UID, 4, 4) == "O" ~ "longitudinal-opinion",
        meta_distribution_channel == "longitudinal" &
          str_sub(UID, 4, 4) == "C" ~ "longitudinal-convenience",
        meta_distribution_channel == "longitudinal" &
          str_sub(UID, 4, 4) == "L" ~ "longitudinal-mail",
        TRUE ~ "unknown"
      ),
      retention = case_when(
        dv_retention == 1 ~ "Refused",
        dv_retention == 2 ~ "Willing but did not participate",
        dv_retention == 3 ~ "Retention"
      )
    ) %>%
    count(retention, dataset) %>%
    pivot_wider(names_from = dataset, values_from = n, values_fill = 0)

  dataset_cols <- intersect(dataset_levels, names(wide))

  wide <- wide %>%
    mutate(Total = rowSums(across(all_of(dataset_cols)))) %>%
    arrange(match(
      retention,
      c("Refused", "Willing but did not participate", "Retention")
    )) %>%
    select(retention, all_of(dataset_cols), Total)

  total_row <- wide %>%
    summarise(across(-retention, sum)) %>%
    mutate(retention = "Total", .before = 1)

  bind_rows(wide, total_row) %>%
    write_csv(file.path("dist", "recode", paste0(filename, ".csv")))
}
