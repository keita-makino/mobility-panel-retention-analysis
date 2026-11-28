# The committee's population for the Chapter 3 logits: California
# first-timers who passed the 2021 screen, minus the A3c/A3d exclusions of
# flag_logit_exclusions(). Without `logit_exclusion` this gives the
# population before those exclusions.
get_logit_eligibility <- function(
  passes_2021_screen,
  logit_first_time,
  is_ca,
  logit_exclusion = NA_character_
) {
  # A saved database stores a missing exclusion as a blank string.
  excluded <- !is.na(logit_exclusion) & nzchar(as.character(logit_exclusion))

  return(passes_2021_screen & logit_first_time & is_ca & !excluded)
}
