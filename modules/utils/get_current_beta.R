get_current_beta <- function() {
  base_path = file.path("dist", CONFIG$ICLV_SPECS$type, "archive")

  folders = list.dirs(base_path, recursive = FALSE, full.names = TRUE)

  if (length(folders) == 0) {
    return(tibble())
  } else {
    # Check if estimates exists from the newer file
    index = length(folders)
    while (index > 0) {
      estimates_file_path = file.path(
        folders[index],
        paste0(CONFIG$ICLV_SPECS$type, "_coefs.csv")
      )
      if (file.exists(estimates_file_path)) {
        return(
          read_csv(
            estimates_file_path
          ) %>%
            select(term, estimate) %>%
            pivot_wider(names_from = term, values_from = estimate)
        )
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
    return(tibble())
  }
}
