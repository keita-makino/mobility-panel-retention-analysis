get_current_beta <- function(output_dir) {
  base_path = file.path("dist", CONFIG$ICLV_SPECS$type, "archive")
  folders = list.dirs(base_path, recursive = FALSE, full.names = TRUE)

  df = tibble()
  found = FALSE

  if (length(folders) == 0) {
    return(tibble())
  } else {
    # Check if estimates exists from the newer file
    for (index in seq(length(folders), 1)) {
      file_counts = list.files(folders[index]) %>% length()
      if (file_counts == 0 & folders[index] != output_dir) {
        unlink(folders[index], recursive = TRUE)
        next
      }
      if (found) {
        next
      }
      estimates_file_path = file.path(
        folders[index],
        paste0(CONFIG$ICLV_SPECS$type, "_coefs.csv")
      )
      if (file.exists(estimates_file_path)) {
        df =
          read_csv(
            estimates_file_path
          ) %>%
          select(term, estimate) %>%
          pivot_wider(names_from = term, values_from = estimate)
        found = TRUE
        next
      }
      iterations_file_path = file.path(
        folders[index],
        paste0(CONFIG$ICLV_SPECS$type, "_iterations.csv")
      )
      if (file.exists(iterations_file_path)) {
        return(
          read_csv(
            iterations_file_path
          ) %>%
            tail(1)
        )
      }
      index = index - 1
    }
  }

  return(df)
}
