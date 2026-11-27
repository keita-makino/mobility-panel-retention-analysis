logit_require_columns <- function(df, columns) {
  missing <- setdiff(columns, names(df))
  if (length(missing)) {
    stop("Missing logit columns: ", paste(missing, collapse = ", "),
         call. = FALSE)
  }
}

join_logit_panel <- function(df_2021, df_2023, ...) {
  logit_require_columns(df_2021, "UID")
  logit_require_columns(df_2023, "ExternalReference")
  flags <- c("started_2023", "reached_2023", "passed_screens_2023", "returned_2023")

  reference <- as.character(df_2023$ExternalReference)
  usable_reference <- !is.na(reference) & nzchar(trimws(reference))
  if (anyDuplicated(reference[usable_reference])) {
    stop("2023 ExternalReference contains duplicate identifiers.", call. = FALSE)
  }

  df_response <- df_2023 %>%
    classify_2023_response(...) %>%
    mutate(ExternalReference = reference) %>%
    filter(usable_reference) %>%
    select(ExternalReference, all_of(flags)) %>%
    mutate(matched_2023 = TRUE)

  df_panel <- df_2021 %>%
    mutate(.logit_uid = as.character(UID)) %>%
    left_join(df_response, by = c(".logit_uid" = "ExternalReference")) %>%
    mutate(across(all_of(c("matched_2023", flags)), ~ coalesce(.x, FALSE))) %>%
    select(-.logit_uid)

  stopifnot(nrow(df_panel) == nrow(df_2021))
  return(df_panel)
}
