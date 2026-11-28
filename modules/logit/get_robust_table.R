get_robust_table <- function(term, effect, variance, scale = 1) {
  se <- scale * sqrt(pmax(variance, 0))
  estimate <- scale * effect
  critical <- stats::qnorm(0.975)
  data.frame(
    term = unname(term), estimate = unname(estimate), robust_se = unname(se),
    robust_t = unname(estimate / se),
    conf_low = unname(estimate - critical * se), conf_high = unname(estimate + critical * se),
    p_value = unname(2 * stats::pnorm(-abs(estimate / se)))
  )
}
