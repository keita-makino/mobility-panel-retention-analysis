# Eligible respondents, those dropped for missing values, and the estimation
# sample with its events: in total, by channel and (Model A) by consent.
get_logit_sample_flow <- function(data, fits) {
  channel <- as.character(convert_labelled_to_factor(data$logit_channel))
  consent <- as.vector(as.logical(haven::zap_labels(data$C)))
  outcomes <- CONFIG$LOGIT_SPECS$outcomes
  rows <- lapply(names(fits), function(model) {
    eligible <- fits[[model]]$eligible_rows
    used <- fits[[model]]$used_rows
    event <- as.vector(as.logical(haven::zap_labels(data[[outcomes[[model]]]]))) %in% TRUE
    groups <- c(
      list(Total = rep(TRUE, nrow(data))),
      setNames(lapply(names(LOGIT_CHANNELS), function(ch) channel %in% ch), names(LOGIT_CHANNELS))
    )
    if (model == "A") {
      groups$Consented <- consent %in% TRUE
      groups$`Not consented` <- consent %in% FALSE
    }
    do.call(rbind, lapply(names(groups), function(group) {
      g <- groups[[group]]
      data.frame(model, group,
        eligible = sum(eligible & g), dropped_missing = sum(eligible & !used & g),
        estimation_n = sum(used & g), events = sum(used & g & event)
      )
    }))
  })
  do.call(rbind, rows)
}
