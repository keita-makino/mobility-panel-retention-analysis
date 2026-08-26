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

  df_recoded <- df_recoded %>%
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
# summary table (Table 1). Subsamples come from recruitment_source; see
# assign_recruitment_source() in recode/distribution.R for how they are derived.
# The column order below follows the consolidation into the four analytical
# channels: 1, then 2, then 3, then 4, then the records excluded from the
# analytic sample.
export_retention_by_dataset <- function(df, filename) {
  dataset_levels <- c(
    "opinion",
    "convenience",
    "mail",
    "longitudinal-opinion",
    "reassigned-opinion",
    "longitudinal-paper",
    "longitudinal-convenience",
    "reassigned-nonopinion",
    "longitudinal-irregular",
    "unrecognized"
  )

  wide <- df %>%
    mutate(
      recruitment_source = replace_na(recruitment_source, "unrecognized"),
      retention = case_when(
        dv_retention == 1 ~ "Refused",
        dv_retention == 2 ~ "Willing but did not participate",
        dv_retention == 3 ~ "Retention"
      )
    ) %>%
    count(retention, recruitment_source) %>%
    pivot_wider(
      names_from = recruitment_source,
      values_from = n,
      values_fill = 0
    )

  unmapped <- setdiff(names(wide), c("retention", dataset_levels))
  if (length(unmapped) > 0) {
    stop(
      "export_retention_by_dataset: recruitment_source values missing from ",
      "dataset_levels, so they would be dropped from the table and its total: ",
      paste(unmapped, collapse = ", ")
    )
  }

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

  result <- bind_rows(wide, total_row)

  if (tail(result$Total, 1) != nrow(df)) {
    stop(
      "export_retention_by_dataset: table total (",
      tail(result$Total, 1),
      ") does not equal nrow(df) (",
      nrow(df),
      ")."
    )
  }

  write_csv(result, file.path("dist", "recode", paste0(filename, ".csv")))
}
