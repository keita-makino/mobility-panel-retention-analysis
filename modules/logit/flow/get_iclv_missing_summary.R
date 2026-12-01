# Missing values of the ICLV model variables (the iv_, dv_ and att_ set that
# filter_data() checks) among `rows`, by flow column: the number missing,
# and the number for whom it is the only missing variable. `variables`
# comes from dist/data/filter_na_summary.csv of the current build.
get_iclv_missing_summary <- function(database, rows, channel, variables) {
  groups <- c(FLOW_FIRST_TIME, FLOW_LONGITUDINAL)
  variables <- intersect(variables, names(database))
  missing <- is.na(as.data.frame(lapply(database[variables], haven::zap_labels)))
  only <- missing & rowSums(missing) == 1

  count_variable <- function(m) {
    n <- vapply(groups, function(g) sum(m & rows & channel %in% g), numeric(1))
    c(n, Total = sum(n))
  }
  summary <- bind_rows(lapply(variables, function(v) {
    bind_rows(
      c(variable = v, measure = "missing", count_variable(missing[, v])),
      c(variable = v, measure = "only missing variable", count_variable(only[, v]))
    )
  })) %>%
    mutate(across(all_of(c(groups, "Total")), as.numeric)) %>%
    filter(Total > 0 | measure == "missing")

  summary %>%
    group_by(variable) %>%
    filter(sum(Total) > 0) %>%
    mutate(missing_total = Total[measure == "missing"]) %>%
    ungroup() %>%
    arrange(desc(missing_total), variable, measure) %>%
    select(-missing_total)
}
