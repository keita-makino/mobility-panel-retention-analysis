run_lr_test <- function(full, reduced, comparison) {
  full_ll <- stats::logLik(full)
  reduced_ll <- stats::logLik(reduced)
  df <- attr(full_ll, "df") - attr(reduced_ll, "df")
  statistic <- max(0, 2 * as.numeric(full_ll - reduced_ll))
  data.frame(comparison, statistic, df, p_value = stats::pchisq(statistic, df, lower.tail = FALSE))
}
