# Committee rule: a predictor with under 1% missing among the eligible
# first-timers drops those cases from every model, so M0, M1 and M2 share one
# sample; 1% or more keeps its "missing" category. A numeric predictor or a
# factor without a "missing" category always drops its missing cases, except
# the zero-filled predictors in CONFIG$LOGIT_SPECS$zero_fill. Shares use all
# eligible first-timers, whatever the model or subset.
get_logit_missing_rule <- function(
  data,
  predictors,
  threshold = CONFIG$LOGIT_SPECS$missing_threshold
) {
  empty <- data.frame(
    variable = character(), eligible_n = integer(), n_missing = integer(),
    percent_missing = numeric(), treatment = character()
  )
  if (!length(predictors)) {
    return(empty)
  }
  eligible <- data$eligible_logit %in% TRUE
  rows <- lapply(predictors, function(variable) {
    x <- get_logit_predictor(data[[variable]][eligible], variable)
    numeric_value <- is.numeric(x) && !is.factor(x)
    missing <- if (numeric_value) !is.finite(x) else is.na(x) | x %in% "missing"
    share <- if (length(x)) mean(missing) else NA_real_
    treatment <- if (!any(missing)) {
      "none missing"
    } else if (variable %in% names(CONFIG$LOGIT_SPECS$zero_fill)) {
      "set to 0 with missing dummy"
    } else if (share < threshold) {
      "drop (under threshold)"
    } else if (!numeric_value && "missing" %in% levels(x)) {
      "keep missing category"
    } else {
      "drop (no missing category)"
    }
    data.frame(variable,
      eligible_n = length(x), n_missing = sum(missing),
      percent_missing = 100 * share, treatment
    )
  })
  rbind(empty, do.call(rbind, rows))
}
