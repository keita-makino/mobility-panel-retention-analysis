# Table 2b: 2021 travel of the ICLV estimation sample by its outcome
# (retained in 2023), for first-time and longitudinal respondents, as column
# percentages. The columns follow the ICLV's channel categories
# (iv_distribution): OP, Non-OP (convenience and mail-online), the first-time
# subtotal, L-OP, L-Non-OP and the total; TRAVEL_ICLV_COLUMNS lists the
# get_flow_panel() channels in each. The rows are the travel measures of
# Table 2 with the logit codings, so the two tables can be read side by side;
# a missing value is its own level. `rows` marks the sample, `channel` gives
# each record's channel (get_flow_panel()) and `in_2023` the outcome, both for
# every record of `data`. The worker-only measures show those not known to
# work or study as their own level, as in Table 2. Levels without a case
# among `rows` are left out.
TRAVEL_ICLV_COLUMNS <- list(
  OP = "OP",
  `Non-OP` = c("Convenience", "Mail-online"),
  `First-time subtotal` = c("OP", "Convenience", "Mail-online"),
  `L-OP` = "L-OP",
  `L-Non-OP` = "L-Non-OP",
  Total = c("OP", "Convenience", "Mail-online", "L-OP", "L-Non-OP")
)

get_travel_comparison_table_iclv <- function(data, rows, channel, in_2023, travel_groups) {
  columns <- TRAVEL_ICLV_COLUMNS
  channel <- channel[rows]
  in_2023 <- in_2023[rows]
  if (anyNA(in_2023) || any(!channel %in% columns$Total)) {
    stop("The outcome is missing or the column unknown in the rows to describe.", call. = FALSE)
  }
  working <- get_logit_predictor(
    data$iv_working_or_studying[rows],
    "iv_working_or_studying"
  ) %in% "Working or studying"
  not_working <- "not_working_or_studying"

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
      for (column in names(columns)) {
        in_column <- channel %in% columns[[column]]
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
