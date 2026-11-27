read_logit_variables <- function() {
  source("settings/logit_variables.R", local = TRUE, encoding = "UTF-8")$value
}

logit_variable_catalogue <- function(variables = read_logit_variables()) {
  rows <- lapply(names(variables), function(name) {
    spec <- variables[[name]]
    data.frame(variable = name, source = I(list(spec$source)), question = spec$question,
               scale = spec$scale, coding = spec$coding, group = spec$group,
               notes = if (is.null(spec$notes)) "" else spec$notes)
  })
  do.call(rbind, rows)
}

logit_variable_sources <- function(catalogue = read_logit_variables()) {
  if (!is.data.frame(catalogue)) return(lapply(catalogue, `[[`, "source"))
  # A previously returned inventory can also be supplied as the catalogue.
  if (is.character(catalogue$source)) return(logit_variable_sources()[catalogue$variable])
  setNames(as.list(catalogue$source), catalogue$variable)
}

logit_factor <- function(x) {
  if (haven::is.labelled(x)) {
    return(haven::as_factor(x, levels = "labels"))
  }
  x
}

logit_predictor <- function(x, variable) {
  x <- logit_factor(x)
  if (variable == "iv_working_or_studying") {
    if (is.numeric(x)) x <- factor(x, levels = 1:2, labels = c("Neither working nor studying", "Working or studying"))
    x <- as.character(x)
    x[is.na(x)] <- "missing"
    return(factor(x, levels = c("Neither working nor studying", "Working or studying", "missing")))
  }
  x
}

logit_eligible_rows <- function(data) {
  if ("eligible_logit" %in% names(data)) {
    return(data$eligible_logit %in% TRUE)
  }
  data$logit_first_time %in% TRUE
}

logit_inventory <- function(
  data = NULL,
  catalogue = logit_variable_catalogue(),
  source_data = NULL,
  excel_path = NULL,
  overwrite_excel = FALSE
) {
  if (!is.data.frame(catalogue)) catalogue <- logit_variable_catalogue(catalogue)
  sources <- logit_variable_sources(catalogue)
  # Keep the inventory table printable; recodes and diagnostics use the named items.
  if (is.list(catalogue$source)) {
    catalogue$source <- vapply(sources, function(items) paste(unique(unlist(items)), collapse = " / "), character(1))
  }
  catalogue$eligible_n <- NA_integer_
  catalogue$percent_missing <- NA_real_
  catalogue$percent_missing_nonconsenters <- NA_real_
  catalogue$flag_missing <- NA
  if (is.null(data)) {
    if (!is.null(excel_path)) {
      write_logit_inventory_xlsx(list(variables = catalogue), excel_path, overwrite = overwrite_excel)
    }
    return(catalogue)
  }

  logit_require_columns(data, c("logit_first_time", "logit_channel", "C", "D1", "R_all"))
  first_time <- logit_eligible_rows(data)
  channel <- logit_factor(data$logit_channel)
  travel <- catalogue$variable[catalogue$group %in% c("V", "S", "O")]
  counts <- cross_tabs <- list()
  for (i in seq_len(nrow(catalogue))) {
    variable <- catalogue$variable[i]
    if (!variable %in% names(data)) next

    if (variable %in% c("logit_shopping", "logit_commute_distance", "logit_weekly_vmt")) {
      cut_points <- attr(data[[variable]], "label", exact = TRUE)
      if (!is.null(cut_points)) catalogue$notes[i] <- paste(catalogue$notes[i], cut_points)
    }
    if (variable == "logit_shared_mobility" && "ever" %in% levels(logit_factor(data[[variable]]))) {
      catalogue$coding[i] <- "Never, ever, missing"
    }

    eligible <- first_time
    if (variable == "D2") {
      eligible <- eligible & data$D1 %in% TRUE & channel != "OP"
    }
    if (variable %in% c("D4", "D5", "R")) {
      eligible <- eligible & data$C %in% TRUE
    }
    x <- logit_predictor(data[[variable]][eligible], variable)
    if (variable %in% paste0("logit_", names(logit_work_references))) {
      status <- logit_predictor(data$iv_working_or_studying[eligible], "iv_working_or_studying")
      x <- as.character(x)
      x[status == "Neither working nor studying"] <- "not_working_or_studying"
      x[status == "missing"] <- "work_status_unknown"
      x <- factor(x)
    }
    missing <- is.na(x) | x %in% "missing"

    catalogue$eligible_n[i] <- length(x)
    if (length(x)) {
      catalogue$percent_missing[i] <- 100 * mean(missing)
      catalogue$flag_missing[i] <- catalogue$percent_missing[i] > 20
    }
    if (variable %in% travel || catalogue$group[i] == "control") {
      nonconsenters <- data$C[eligible] %in% FALSE
      if (any(nonconsenters)) {
        catalogue$percent_missing_nonconsenters[i] <- 100 * mean(missing[nonconsenters])
      }
    }
    if (is.numeric(x) && !is.factor(x)) next

    distribution <- table(x, useNA = "ifany")
    shares <- if (length(x)) 100 * as.numeric(distribution) / length(x) else rep(NA_real_, length(distribution))
    counts[[variable]] <- data.frame(
      category = names(distribution), n = as.integer(distribution), percent = shares,
      flag_sparse = as.integer(distribution) > 0 & shares < 5,
      flag_dominant = shares > 85
    )
    if (variable %in% travel) {
      tab <- table(x, channel[eligible], data$R_all[eligible], useNA = "ifany")
      cross_tabs[[variable]] <- list(count = tab, percent = 100 * prop.table(tab, c(2, 3)))
    }
  }
  if (is.null(source_data)) {
    source_data <- data
  } else {
    # The saved panel and survey export can have different row orders.
    logit_require_columns(data, "meta_response_id")
    logit_require_columns(source_data, "meta_response_id")
    ids <- source_data$meta_response_id
    rows <- match(data$meta_response_id, ids)
    if (anyNA(ids) || anyDuplicated(ids) || anyNA(rows)) stop("Cannot align survey items to the panel.")
    source_data <- source_data[rows, , drop = FALSE]
  }
  result <- list(
    variables = catalogue,
    candidate_missingness = logit_candidate_missingness(source_data, first_time, data$C, sources),
    survey_travel = logit_survey_travel_inventory(source_data[first_time, , drop = FALSE], sources),
    category_counts = counts,
    travel_by_channel_and_return = cross_tabs,
    disposition = logit_disposition_counts(data),
    missing_rule = logit_missing_exclusions(data, catalogue),
    work_item_display = logit_work_item_display(data, source_data, first_time, sources)
  )
  if ("logit_vmt_weekly_flag" %in% names(data)) {
    flag <- as.numeric(haven::zap_labels(data$logit_vmt_weekly_flag[first_time]))
    result$vmt_adjustment <- c(annual_divided_by_52 = sum(flag %in% 1), ambiguous_kept = sum(flag %in% 2),
                               annual_set_to_missing = sum(flag %in% 3))
  }
  if ("status_2023" %in% names(data)) {
    result$status_2023_tables <- logit_status_2023_tables(data)
  }
  if ("logit_monthly_modes" %in% names(data)) {
    monthly_modes <- logit_factor(data$logit_monthly_modes[first_time])
    mode_variables <- intersect(
      c("logit_transit", "logit_ridehailing", "logit_shared_mobility", "logit_walking", "logit_bicycling"),
      names(data)
    )
    mode_use <- data[first_time, mode_variables, drop = FALSE]
    result$monthly_modes_by_use <- lapply(mode_use, function(use) {
      table(monthly_modes = monthly_modes, use = logit_factor(use), useNA = "ifany")
    })
  }
  if (!is.null(excel_path)) {
    write_logit_inventory_xlsx(result, excel_path, overwrite = overwrite_excel)
  }
  return(result)
}

# Apply the committee's 1% rule (`logit_missing_rule()`) to the channel,
# control and travel variables in the catalogue, and count the eligible
# first-timers it drops, by channel and consent status.
logit_missing_exclusions <- function(data, catalogue = logit_variable_catalogue()) {
  predictors <- intersect(catalogue$variable[catalogue$group %in% c("channel", "control", "V", "S", "O")], names(data))
  if (!length(predictors)) return(NULL)
  rule <- logit_missing_rule(data, predictors)
  rule$group <- catalogue$group[match(rule$variable, catalogue$variable)]
  rule <- rule[c("variable", "group", "eligible_n", "n_missing", "percent_missing", "treatment")]

  eligible <- logit_eligible_rows(data)
  missing_in <- function(variables) {
    flags <- lapply(variables, function(variable) {
      x <- logit_predictor(data[[variable]][eligible], variable)
      if (is.numeric(x) && !is.factor(x)) !is.finite(x) else is.na(x) | x %in% "missing"
    })
    Reduce(`|`, flags, rep(FALSE, sum(eligible)))
  }
  under <- missing_in(rule$variable[rule$treatment == "drop (under threshold)"])
  no_category <- missing_in(rule$variable[rule$treatment == "drop (no missing category)"])
  consent <- dplyr::case_when(data$C[eligible] %in% TRUE ~ "Consented", data$C[eligible] %in% FALSE ~ "Not consented",
                              TRUE ~ "Consent unknown")
  groups <- list(All = rep("All", sum(eligible)),
                 Channel = as.character(logit_factor(data$logit_channel[eligible])), Consent = consent)
  exclusions <- do.call(rbind, lapply(names(groups), function(name) {
    g <- groups[[name]]
    do.call(rbind, lapply(unique(g), function(level) {
      rows <- g == level
      data.frame(group = if (name == "All") "All" else paste0(name, ": ", level), n = sum(rows),
                 dropped_under_1_percent = sum(under[rows]), dropped_no_missing_category = sum(no_category[rows]),
                 dropped_total = sum((under | no_category)[rows]))
    }))
  }))
  list(rule = rule, exclusions = exclusions)
}

# Display status of the work items and the monthly mode count among eligible
# first-timers (committee, 2026-11-26). In the 2021 export a blank (NA) item
# was not displayed and -99999 was displayed but unanswered. The 2021 Qualtrics
# survey files show C7 and E2 only to respondents who checked a 2021 student
# option in C1 or one of the six work options in C2, the same rule as
# `iv_working_or_studying`. E4 (commute modes) is hidden for workers/students
# who answered Never to both C7a and C7b. Returns aggregate tables only.
logit_work_item_display <- function(data, source_data, eligible, sources = logit_variable_sources()) {
  c01 <- paste0("c01_student_", c("full_inperson", "full_online", "part_inperson", "part_online", "online_class"),
                "_2021_dv")
  c02 <- paste0("c02_work_", c("full", "part", "self_employ", "2jobs", "unpaid", "other",
                               "homemaker", "retired", "unemployed", "searching"), "_2021_dv")
  c07a <- sources$logit_commute_frequency$item
  c07b <- "c07b_work_location_other_2021"
  items <- list(
    "C7a commute frequency" = list(source = c07a, model = "logit_commute_frequency"),
    "C7c remote work" = list(source = sources$logit_remote_work$item, model = "logit_remote_work"),
    "E2 commute distance" = list(source = unlist(sources$logit_commute_distance, use.names = FALSE),
                                 model = "logit_commute_distance")
  )
  modes <- sources$logit_monthly_modes
  mode_items <- unique(unlist(modes, use.names = FALSE))
  needed_source <- c(c01, c02, c07b, unlist(lapply(items, `[[`, "source")), mode_items)
  needed_data <- c("iv_working_or_studying", "logit_channel", "logit_monthly_modes", vapply(items, `[[`, "", "model"))
  if (!all(needed_source %in% names(source_data)) || !all(needed_data %in% names(data))) return(NULL)

  d <- source_data[eligible, , drop = FALSE]
  number <- function(x) suppressWarnings(as.numeric(haven::zap_labels(x)))
  is_missing_category <- function(variable) as.character(logit_factor(data[[variable]][eligible])) %in% "missing"
  status <- as.character(logit_predictor(data$iv_working_or_studying[eligible], "iv_working_or_studying"))
  status[status == "missing"] <- "Unknown"
  checked <- function(columns) Reduce(`|`, lapply(d[columns], function(x) number(x) %in% 1))
  c2 <- dplyr::case_when(
    checked(c02[1:4]) ~ "Paid work (full-time, part-time, self-employed, two or more jobs)",
    checked(c02[5:6]) ~ "Unpaid or other work only",
    checked(c02[7:10]) ~ "Not working only (homemaker, retired, unemployed, looking for work)",
    TRUE ~ "Nothing checked"
  )
  channel <- logit_factor(data$logit_channel[eligible])
  groups <- list(
    All = list(values = rep("All", nrow(d)), levels = "All"),
    "Working/studying" = list(values = status,
                              levels = c("Working or studying", "Neither working nor studying", "Unknown")),
    "C2 (2021)" = list(values = c2, levels = sort(unique(c2))),
    Channel = list(values = as.character(channel), levels = if (is.factor(channel)) levels(channel) else sort(unique(channel)))
  )
  by_group <- function(counts) {
    do.call(rbind, lapply(names(groups), function(name) {
      g <- groups[[name]]
      do.call(rbind, lapply(intersect(g$levels, g$values), function(level) {
        rows <- g$values == level
        cbind(data.frame(group = if (name == "All") "All" else paste0(name, ": ", level), n = sum(rows)),
              as.data.frame(lapply(counts, function(x) sum(x[rows]))))
      }))
    }))
  }

  tables <- lapply(items, function(item) {
    values <- lapply(d[item$source], number)
    answered <- Reduce(`|`, lapply(values, function(x) !is.na(x) & x >= 0))
    unanswered <- !answered & Reduce(`|`, lapply(values, function(x) x %in% -99999))
    not_shown <- Reduce(`&`, lapply(values, is.na))
    by_group(list(answered = answered, not_shown = not_shown, shown_unanswered = unanswered,
                  other_code = !answered & !unanswered & !not_shown,
                  model_missing_category = is_missing_category(item$model)))
  })

  # Monthly mode count: causes of the missing category, and the count if the
  # E4 items hidden by design were treated as not used for commuting.
  mode_values <- lapply(d[mode_items], number)
  e4_hidden <- status == "Working or studying" & number(d[[c07a]]) %in% 0 & number(d[[c07b]]) %in% 0
  unanswered <- Reduce(`|`, lapply(mode_values, function(x) x %in% -99999))
  mode_missing <- is_missing_category("logit_monthly_modes")
  use <- lapply(mode_values, function(x) ifelse(x %in% 3:6, TRUE, ifelse(x %in% 0:2, FALSE, NA)))
  skip <- status == "Neither working nor studying" | e4_hidden
  commute <- grepl("^e04", names(use))
  use[commute] <- lapply(use[commute], function(x) {
    x[is.na(x) & skip] <- FALSE
    x
  })
  missing_if_not_used <- is.na(logit_monthly_mode_count(as.data.frame(use), modes))
  tables[["Mode count"]] <- by_group(list(
    missing = mode_missing,
    e4_hidden_by_design = mode_missing & e4_hidden,
    shown_but_unanswered = mode_missing & !e4_hidden & unanswered,
    other = mode_missing & !e4_hidden & !unanswered,
    missing_if_hidden_e4_not_used = missing_if_not_used
  ))
  tables
}

logit_candidate_missingness <- function(data, first_time, consent = data$C, sources = logit_variable_sources()) {
  candidates <- c("weekly_vmt", "commute_distance", "monthly_modes", "transit", "shared_mobility", "shopping")
  groups <- list(first_time = first_time, nonconsenters = first_time & consent %in% FALSE)
  result <- list(data.frame(candidate = character(), source = character(), group = character(),
                            eligible_n = integer(), percent_missing = numeric()))
  for (candidate in candidates) {
    columns <- unlist(sources[[paste0("logit_", candidate)]], use.names = FALSE)
    if (candidate == "monthly_modes") {
      # Accept both the named items and older catalogues that used globs.
      columns <- unique(unlist(lapply(columns, function(pattern) {
        grep(utils::glob2rx(pattern), names(data), value = TRUE)
      })))
    }
    for (source in intersect(columns, names(data))) {
      x <- data[[source]]
      missing <- is.na(x)
      if (is.character(x)) missing <- missing | !nzchar(trimws(x))
      for (group in names(groups)) {
        observed <- missing[groups[[group]]]
        result[[length(result) + 1L]] <- data.frame(
          candidate, source, group, eligible_n = length(observed),
          percent_missing = if (length(observed)) 100 * mean(observed) else NA_real_
        )
      }
    }
  }
  do.call(rbind, result)
}

# Supply the 2021 source items to inspect parsing before blanks and invalid
# responses enter the same model category. Return aggregate tables only.
logit_survey_travel_inventory <- function(data, sources = logit_variable_sources()) {
  result <- list()
  has_items <- function(items) length(items) > 0 && all(unlist(items, use.names = FALSE) %in% names(data))
  transit <- sources$logit_transit
  if (has_items(transit)) {
    result$bus_by_rail <- table(bus = logit_factor(data[[transit$bus]]),
                                rail = logit_factor(data[[transit$rail]]), useNA = "ifany")
  }
  commute <- sources$logit_commute_frequency$item
  remote <- sources$logit_remote_work$item
  if (has_items(commute) && has_items(remote)) {
    result$commute_by_remote <- table(commute = logit_factor(data[[commute]]),
                                      remote = logit_factor(data[[remote]]), useNA = "ifany")
  }
  shared <- sources$logit_shared_mobility
  if (has_items(shared)) {
    recent <- data[[shared$bike]] %in% 2 | data[[shared$scooter]] %in% 2
    result$recent_shared_mobility <- c(n = sum(recent), denominator = length(recent))
  }
  # Q15 days walked or bicycled for leisure/exercise: blanks by whether the
  # rest of the grid was answered, and entries above 7 days a week.
  for (name in c("logit_walking", "logit_bicycling")) {
    q15 <- sources[[name]]
    if (!has_items(q15) || !length(q15$grid)) next
    blank <- lapply(data[unique(q15$grid)], function(x) {
      s <- trimws(as.character(haven::zap_labels(x)))
      is.na(s) | s == "" | s == as.character(logit_unanswered_code)
    })
    item_blank <- blank[[q15$item]]
    grid_blank <- Reduce(`&`, blank)
    days <- suppressWarnings(as.numeric(trimws(as.character(haven::zap_labels(data[[q15$item]])))))
    whole <- !item_blank & !is.na(days) & days >= 0 & days == floor(days)
    result[[paste0(sub("^logit_", "", name), "_days")]] <- c(
      blank_whole_grid = sum(item_blank & grid_blank),
      blank_other_rows_answered = sum(item_blank & !grid_blank),
      above_7 = sum(whole & days > 7),
      other_invalid = sum(!item_blank & !whole),
      valid_0_to_7 = sum(whole & days <= 7)
    )
  }
  items <- list()
  order_items <- unlist(sources$logit_shopping, use.names = FALSE)
  if (has_items(order_items)) {
    grid <- logit_order_grid(data, sources$logit_shopping)
    items <- grid$items
    result$order_blanks <- c(all_blank = sum(grid$blanks == length(order_items)),
                             some_blank = sum(grid$blanks > 0 & grid$blanks < length(order_items)),
                             none_blank = sum(grid$blanks == 0))
    result$order_totals_over_30 <- sum(grid$total > 30, na.rm = TRUE)
  }
  distance_items <- unlist(c(sources$logit_commute_distance, sources$logit_weekly_vmt), use.names = FALSE)
  for (name in intersect(distance_items, names(data))) {
    items[[name]] <- logit_parse_number(data[[name]])
  }
  if (length(items)) {
    result$typed_numbers <- do.call(rbind, lapply(names(items), function(name) {
      item <- items[[name]]
      percentage <- function(status) if (nrow(item)) 100 * mean(item$status == status) else NA_real_
      data.frame(source = name, eligible_n = nrow(item), percent_blank = percentage("blank"),
                 percent_range_or_word = percentage("range_or_word"), percent_invalid = percentage("invalid"),
                 count_over_30 = if (name %in% order_items) sum(item$value > 30, na.rm = TRUE) else NA_integer_)
    }))
    status_labels <- c(numeric = "Numeric text", range_or_word = "Range or word", invalid = "Invalid")
    result$typed_number_details <- imap_dfr(items, function(item, name) {
      raw <- data[[name]]
      entered <- !is.numeric(raw) & item$status != "blank"
      data.frame(source = rep(name, sum(entered)), input = as.character(raw[entered]),
                 parsed_value = item$value[entered], status = unname(status_labels[item$status[entered]])) %>%
        count(source, input, parsed_value, status, sort = TRUE)
    })
    result$common_invalid_strings <- lapply(names(items), function(name) {
      invalid <- as.character(data[[name]][items[[name]]$status == "invalid"])
      head(sort(table(trimws(invalid)), decreasing = TRUE), 10)
    })
    names(result$common_invalid_strings) <- names(items)
  }
  result
}

logit_disposition_counts <- function(data) {
  logit_require_columns(data, c(
    "logit_first_time", "logit_channel", "D1", "D2", "C", "D3", "D3_mismatch",
    "D3_response_exception", "D4", "D5", "R"
  ))
  eligible <- logit_eligible_rows(data)
  by_channel <- split(which(eligible), logit_factor(data$logit_channel[eligible]))
  summarize <- function(rows) {
    d <- data[rows, ]
    consented <- d$C %in% TRUE
    c(
      first_time = nrow(d), no_email = sum(d$D1 %in% FALSE),
      opted_out = sum(d$D2 %in% TRUE), consented = sum(consented),
      unknown_consent = sum(is.na(d$C)), invited = sum(d$D3 %in% TRUE),
      unknown_invitation = sum(is.na(d$D3)), invitation_mismatch = sum(d$D3_mismatch %in% TRUE),
      nonconsenter_in_2023 = sum(d$D3_response_exception %in% TRUE),
      bounced = sum(d$D4 %in% TRUE), unknown_bounce = sum(consented & is.na(d$D4)),
      started = sum(d$D5 %in% TRUE), not_started = sum(d$D5 %in% FALSE),
      unknown_start = sum(consented & is.na(d$D5)),
      started_unqualified = sum(d$D5 %in% TRUE & d$R %in% FALSE),
      returned = sum(d$R %in% TRUE)
    )
  }
  by_channel$Total <- which(eligible)
  as.data.frame(do.call(rbind, lapply(by_channel, summarize)))
}

logit_status_2023_tables <- function(data) {
  logit_require_columns(data, c("status_2023", "logit_channel"))
  df_status <- data[logit_eligible_rows(data), , drop = FALSE]
  channel <- logit_factor(df_status$logit_channel)
  status <- as.character(df_status$status_2023)
  status[is.na(status) | status == ""] <- "Unclassified"
  status_levels <- c("NE", "OO", "ND", "NR", "BO", "SO", "IE", "RT", "Unclassified")

  counts <- table(status = factor(status, status_levels), channel = channel)
  result <- list(status_by_channel = addmargins(counts))
  if ("screening_reason_2023" %in% names(df_status)) {
    screened_out <- status == "SO"
    reason <- as.character(df_status$screening_reason_2023[screened_out])
    reason[is.na(reason) | reason == ""] <- "Unknown reason"
    reason_levels <- unique(c("Early attention check", "Speeder", reason))
    counts_by_reason <- table(reason = factor(reason, reason_levels), channel = channel[screened_out])
    result$so_by_reason <- addmargins(counts_by_reason)
  }
  return(result)
}
