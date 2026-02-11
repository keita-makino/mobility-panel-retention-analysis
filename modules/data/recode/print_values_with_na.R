print_values_with_na <- function(df, target_var, source_vars) {
  target_var_name <- rlang::as_label(rlang::enquo(target_var))
  file_name <- paste0("na_values_", target_var_name, ".csv")
  file_path <- file.path("dist", "recode", file_name)

  if (any(is.na(df %>% pull({{ target_var }})))) {
    print(paste("Writing NA values summary for", target_var_name))

    df %>%
      filter(
        is.na({{ target_var }}) |
          str_detect({{ target_var }}, "-\\d{5}")
      ) %>%
      group_by(pick({{ source_vars }}), meta_distribution_channel) %>%
      count() %>%
      arrange(desc(n)) %>%
      write_csv(file_path)
  } else {
    # If file exists, remove it
    if (file.exists(file_path)) {
      file.remove(file_path)
    }
  }
}
