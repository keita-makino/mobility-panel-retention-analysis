# Table 2: 2021 travel of those in and not in the 2023 data (the Model A
# outcome), by channel and for all channels, as column percentages. `rows`
# marks the respondents to describe (Model A's estimation sample). The
# worker-only measures show those not known to work or study as their own
# level; the models code them in the base level, next to the working-status
# control. Levels without a case among `rows` are left out.
get_travel_comparison_table <- function(data, rows, travel_groups) {
  channel_variable <- CONFIG$LOGIT_SPECS$variables$channel
  outcome <- CONFIG$LOGIT_SPECS$outcomes[["A"]]
  channel <- as.character(convert_labelled_to_factor(data[[channel_variable]]))[rows]
  in_2023 <- as.vector(as.logical(haven::zap_labels(data[[outcome]])))[rows]
  if (anyNA(channel) || anyNA(in_2023)) {
    stop("Channel or ", outcome, " is missing in the rows to describe.", call. = FALSE)
  }
  working <- get_logit_predictor(
    data$iv_working_or_studying[rows],
    "iv_working_or_studying"
  ) %in% "Working or studying"
  not_working <- "not_working_or_studying"

  columns <- c(names(LOGIT_CHANNELS), "All")
  tables <- list()
  for (group in names(travel_groups)) {
    for (variable in travel_groups[[group]]) {
      x <- get_logit_predictor(data[[variable]][rows], variable)
      level_names <- levels(x)
      x <- as.character(x)
      if (variable %in% CONFIG$LOGIT_SPECS$worker_only) {
        x[!working] <- not_working
        level_names <- c(not_working, level_names)
      }
      if (anyNA(x) || any(!x %in% level_names)) {
        stop(variable, " has values outside its levels in the rows to describe.", call. = FALSE)
      }
      level_names <- level_names[level_names %in% x]
      for (column in columns) {
        in_column <- if (column == "All") rep(TRUE, length(x)) else channel == column
        for (returned in c(TRUE, FALSE)) {
          cases <- in_column & in_2023 == returned
          n <- vapply(level_names, function(level) sum(cases & x == level), numeric(1))
          tables[[length(tables) + 1L]] <- data.frame(
            group,
            variable,
            level = level_names,
            channel = column,
            in_2023 = returned,
            n = unname(n),
            column_n = sum(cases),
            percent = unname(100 * n / sum(cases))
          )
        }
      }
    }
  }

  return(do.call(rbind, tables))
}
