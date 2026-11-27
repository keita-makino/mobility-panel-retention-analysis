classify_2023_response <- function(
  df_2023,
  criteria = source("settings/logit_2023.R", local = TRUE)$value
) {
  if (!is.data.frame(df_2023)) {
    stop("df_2023 must be a data frame.", call. = FALSE)
  }

  stages <- c("started", "reached", "passed_screens")
  if (!is.list(criteria) || length(criteria) != length(stages) ||
      !setequal(names(criteria), stages)) {
    stop("criteria must contain started, reached, and passed_screens.",
         call. = FALSE)
  }

  evaluate_criterion <- function(stage) {
    criterion <- criteria[[stage]]
    if (is.null(criterion)) {
      return(rep(TRUE, nrow(df_2023)))
    }
    if (!is.function(criterion)) {
      stop(stage, " criterion must be NULL or a function.", call. = FALSE)
    }

    result <- criterion(df_2023)
    if (!is.logical(result) || !is.null(dim(result)) ||
        length(result) != nrow(df_2023) || anyNA(result)) {
      stop(stage, " criterion must return one TRUE or FALSE per row.",
           call. = FALSE)
    }
    result
  }

  started <- evaluate_criterion("started")
  reached <- started & evaluate_criterion("reached")
  passed_screens <- reached & evaluate_criterion("passed_screens")

  df_2023$started_2023 <- started
  df_2023$reached_2023 <- reached
  df_2023$passed_screens_2023 <- passed_screens
  df_2023$returned_2023 <- passed_screens

  message(
    "2023 responses started = ", sum(started),
    ", reached = ", sum(reached),
    ", passed screens = ", sum(passed_screens)
  )
  df_2023
}
