# Benjamini-Hochberg and Bonferroni p-values for the travel AMEs of one fit.
# The family is every term of a travel variable in `effects`, missing levels
# included; the other terms (channel, controls, income and its missing
# dummy) get NA. The unadjusted p-values are the robust ones in p_value.
adjust_p_values <- function(effects, travel) {
  variable <- sub(":.*$", "", effects$term)
  family <- variable %in% travel
  effects$p_bh <- NA_real_
  effects$p_bonferroni <- NA_real_
  effects$p_bh[family] <- stats::p.adjust(effects$p_value[family], method = "BH")
  effects$p_bonferroni[family] <- stats::p.adjust(effects$p_value[family], method = "bonferroni")
  return(effects)
}
