# The 2021 export stores a displayed but unanswered entry as -99999.
logit_unanswered_code <- -99999

logit_parse_number <- function(x) {
  if (is.numeric(x)) {
    value <- as.numeric(x)
    blank <- is.na(value) | value %in% logit_unanswered_code
    value[blank | !is.finite(value) | value < 0] <- NA_real_
    status <- ifelse(blank, "blank", ifelse(is.na(value), "invalid", "numeric"))
    return(data.frame(value, status))
  }
  s <- tolower(trimws(as.character(x)))
  blank <- is.na(s) | s == "" | s == as.character(logit_unanswered_code)
  s[blank] <- ""
  number <- "(?:[0-9]+(?:\\.[0-9]*)?|\\.[0-9]+)"
  numeric_input <- grepl(paste0("^", number, "$"), s, perl = TRUE)
  value <- rep(NA_real_, length(s))
  value[numeric_input] <- as.numeric(s[numeric_input])
  s <- chartr("\u2013\u2014", "--", enc2utf8(s))
  range_pattern <- paste0("^(", number, ")\\s*-\\s*(", number, ")$")
  ranges <- grepl(range_pattern, s, perl = TRUE)
  lo <- as.numeric(sub(range_pattern, "\\1", s[ranges], perl = TRUE))
  hi <- as.numeric(sub(range_pattern, "\\2", s[ranges], perl = TRUE))
  value[ranges] <- ifelse(lo <= hi, lo / 2 + hi / 2, NA_real_)
  words <- c("once" = 1, "o" = 0, "none" = 0, "no" = 0, "2 a month" = 2, "<1" = 0.5,
             "&lt;1" = 0.5, "less than once a month" = 0.5)
  mapped <- s %in% names(words)
  value[mapped] <- unname(words[s[mapped]])
  value[!is.finite(value) | value < 0] <- NA_real_
  status <- rep("invalid", length(s))
  status[numeric_input & !is.na(value)] <- "numeric"
  status[(ranges | mapped) & !is.na(value)] <- "range_or_word"
  status[blank] <- "blank"
  data.frame(value, status)
}

logit_order_grid <- function(data, order_sources = logit_variable_sources()$logit_shopping) {
  columns <- unlist(order_sources, use.names = FALSE)
  logit_require_columns(data, columns)
  items <- lapply(data[columns], logit_parse_number)
  values <- as.data.frame(lapply(items, `[[`, "value"))
  status <- as.data.frame(lapply(items, `[[`, "status"))
  blanks <- rowSums(status == "blank")
  total <- rowSums(values, na.rm = TRUE)
  total[blanks == length(items) | rowSums(status == "invalid") > 0] <- NA_real_
  list(total = total, blanks = blanks, items = items)
}

# With one unanswered item, the maximum is known only if the other
# item already establishes the highest possible category.
logit_pair_max <- function(a, b, highest) {
  a[!a %in% 0:highest] <- NA_real_
  b[!b %in% 0:highest] <- NA_real_
  result <- pmax(a, b)
  result[a %in% highest | b %in% highest] <- highest
  result
}

# Some weekly VMT entries look like annual mileage (committee, 2026-11-26).
# Applied to miles after any kilometer conversion: 5,000 or more is treated as
# annual and divided by 52, and a result still above 2,000 becomes missing;
# values above 2,000 and below 5,000 are ambiguous and kept as reported.
logit_adjust_weekly_vmt <- function(miles) {
  stopifnot(is.numeric(miles))
  annual <- !is.na(miles) & miles >= 5000
  value <- ifelse(annual, miles / 52, miles)
  too_large <- annual & value > 2000
  value[too_large] <- NA_real_
  ambiguous <- !is.na(miles) & miles > 2000 & miles < 5000
  flag <- dplyr::case_when(too_large ~ 3, annual ~ 1, ambiguous ~ 2, !is.na(miles) ~ 0)
  flag <- haven::labelled(flag, labels = c(
    "Not adjusted" = 0, "Annual, divided by 52" = 1, "Ambiguous (2,000-5,000), kept" = 2,
    "Annual, still above 2,000 after dividing; set to missing" = 3
  ))
  list(value = value, flag = flag)
}

logit_transit_band <- function(x) {
  dplyr::case_when(x == 0 ~ 0L, x %in% 1:2 ~ 1L, x == 3 ~ 2L, x %in% 4:6 ~ 3L)
}

logit_survey_monthly_modes <- function(data, modes) {
  items <- unique(unlist(modes, use.names = FALSE))
  logit_require_columns(data, items)

  monthly_use <- data %>%
    ungroup() %>%
    transmute(
      across(all_of(items), ~ case_when(
        .x %in% 3:6 ~ TRUE,
        .x %in% 0:2 ~ FALSE,
        TRUE ~ NA
      ))
    )
  # Committee (2026-11-26): a blank item means the mode was not used, unless
  # every commute and leisure item is blank; then the count is missing.
  all_blank <- rowSums(!is.na(monthly_use)) == 0
  monthly_use <- monthly_use %>% mutate(across(everything(), ~ coalesce(.x, FALSE)))
  count <- logit_monthly_mode_count(monthly_use, modes)
  # This also covers the structural skip: blank commute items of known
  # nonworkers/nonstudents count as not used, as before.
  count[all_blank] <- NA
  return(count)
}

recode_logit_survey_travel <- function(data, breaks = list(), distance_unit = "miles",
                                      sources = logit_variable_sources()) {
  transit_items <- sources$logit_transit
  shared_items <- sources$logit_shared_mobility
  distance_items <- sources$logit_commute_distance
  vmt_items <- sources$logit_weekly_vmt
  logit_require_columns(data, c("eligible_logit", "iv_working_or_studying",
                                unlist(c(transit_items, shared_items, distance_items, vmt_items), use.names = FALSE)))
  eligible <- data$eligible_logit %in% TRUE
  workers <- data$iv_working_or_studying %in% 2
  distance <- logit_distance_miles(
    logit_parse_number(data[[distance_items$miles]])$value,
    logit_parse_number(data[[distance_items$kilometers]])$value, distance_unit)
  if (is.null(breaks$commute_distance)) {
    breaks$commute_distance <- logit_tertile_breaks(distance[eligible & workers])
  }

  vmt <- logit_adjust_weekly_vmt(logit_distance_miles(
    logit_parse_number(data[[vmt_items$miles]])$value,
    logit_parse_number(data[[vmt_items$kilometers]])$value,
    distance_unit
  ))
  weekly_vmt <- vmt$value
  data$logit_vmt_weekly_adj <- weekly_vmt
  data$logit_vmt_weekly_flag <- vmt$flag
  if (is.null(breaks$weekly_vmt)) {
    breaks$weekly_vmt <- logit_tertile_breaks(weekly_vmt[eligible & weekly_vmt > 0])
  }
  monthly_modes <- logit_survey_monthly_modes(data, sources$logit_monthly_modes)

  bus <- logit_transit_band(data[[transit_items$bus]])
  rail <- logit_transit_band(data[[transit_items$rail]])
  transit <- c("not_available", "less_than_monthly", "monthly", "weekly_or_more")
  q7 <- logit_q7_recency(data, shared_items$grid)
  bike <- q7[[shared_items$bike]]
  scooter <- q7[[shared_items$scooter]]
  recency <- logit_pair_max(bike, scooter, 2)

  total <- logit_order_grid(data, sources$logit_shopping)$total
  if (is.null(breaks$shopping)) {
    breaks$shopping <- logit_tertile_breaks(total[eligible & !is.na(total) & total > 0])
  }
  cuts <- breaks$shopping
  if (!is.numeric(cuts) || length(cuts) != 2L || any(!is.finite(cuts)) ||
      cuts[1] <= 0 || cuts[2] <= cuts[1]) stop("Invalid online-order tertile cut points.")
  shopping <- as.character(cut(total, c(-Inf, cuts, Inf),
                               labels = c("lower_frequency", "middle_frequency", "higher_frequency")))
  shopping[total %in% 0] <- "none"
  travel_inputs <- list(
    weekly_vmt = weekly_vmt,
    monthly_modes = monthly_modes,
    commute_distance = distance,
    transit = transit[1L + logit_pair_max(bus, rail, 3)],
    shared_mobility = c("never", "not_last_30_days", "last_30_days")[1L + recency],
    shopping = shopping
  )
  data <- recode_logit_travel(data, inputs = travel_inputs, breaks = breaks, sources = sources)
  attr(data$logit_shopping, "label") <- paste("Positive monthly order total cut points:",
                                               paste(format(cuts, digits = 12), collapse = ", "))
  attr(data$logit_commute_distance, "label") <- paste("Worker/student distance cut points (miles):",
      paste(format(breaks$commute_distance, digits = 12), collapse = ", "))
  attr(data$logit_weekly_vmt, "label") <- paste("Positive adjusted weekly VMT cut points (miles):",
      paste(format(breaks$weekly_vmt, digits = 12), collapse = ", "))
  if (any(eligible) && mean(recency[eligible] %in% 2) < 0.05) {
    ever <- dplyr::case_when(bike %in% 1:2 | scooter %in% 1:2 ~ "ever",
                             bike %in% 0 & scooter %in% 0 ~ "never")
    data$logit_shared_mobility <- logit_category(ever, c("never", "ever"))
  }
  data
}
