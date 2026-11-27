logit_labelled <- function(x, levels) {
  codes <- seq_along(levels)
  haven::labelled(as.double(match(x, levels)), labels = setNames(as.double(codes), levels))
}

logit_category <- function(x, levels) {
  x <- as.character(x)
  if (any(!is.na(x) & !x %in% c(levels, "missing"))) {
    stop("Unexpected logit category. Check the configured response coding.", call. = FALSE)
  }
  x[is.na(x)] <- "missing"
  logit_labelled(x, c(levels, "missing"))
}

logit_distance_miles <- function(miles, kilometers, prefer) {
  stopifnot(is.numeric(miles), is.numeric(kilometers), length(miles) == length(kilometers))
  prefer <- match.arg(prefer, c("miles", "kilometers"))
  miles[!is.finite(miles) | miles < 0] <- NA_real_
  kilometers[!is.finite(kilometers) | kilometers < 0] <- NA_real_
  from_kilometers <- kilometers / 1.609344
  if (prefer == "kilometers") {
    return(ifelse(is.na(from_kilometers), miles, from_kilometers))
  }
  ifelse(is.na(miles), from_kilometers, miles)
}

logit_tertile_breaks <- function(x) {
  x <- x[is.finite(x)]
  if (length(unique(x)) < 3L) {
    stop("Tertiles need at least three distinct values.", call. = FALSE)
  }
  breaks <- stats::quantile(x, c(1 / 3, 2 / 3), names = FALSE)
  if (diff(breaks) <= 0 || length(unique(cut(x, c(-Inf, breaks, Inf)))) < 3L) {
    stop("Ties prevent three nonempty tertiles. Supply agreed cut points.", call. = FALSE)
  }
  breaks
}

logit_monthly_mode_count <- function(data, modes) {
  # Each mode maps to one or more logical columns, such as commute and leisure
  # use of the same mode. NA means the input cannot establish monthly use.
  if (!length(modes) || any(lengths(modes) == 0L)) {
    stop("Specify the input columns for each distinct mode.", call. = FALSE)
  }
  columns <- unique(unlist(modes, use.names = FALSE))
  logit_require_columns(data, columns)
  if (!all(vapply(data[columns], is.logical, logical(1)))) {
    stop("Monthly-use indicators must be logical.", call. = FALSE)
  }
  used <- lapply(modes, function(items) Reduce(`|`, data[items]))
  rowSums(as.data.frame(used))
}

# 2021 Q7 asks how recently each of carsharing, ridehailing, bikesharing and
# shared e-scooters was used (0 = never, 1 = not in the last 30 days,
# 2 = in the last 30 days). A blank row counts as never used when any row of
# Q7 is answered; an all-blank Q7 stays missing (committee, 2026-11-26).
logit_q7_recency <- function(data, items) {
  if (!length(items)) stop("Specify the Q7 grid items.", call. = FALSE)
  logit_require_columns(data, items)
  values <- lapply(data[items], function(x) {
    x <- as.numeric(haven::zap_labels(x))
    x[!x %in% 0:2] <- NA_real_
    x
  })
  answered_any <- Reduce(`|`, lapply(values, function(x) !is.na(x)))
  lapply(values, function(x) {
    x[is.na(x) & answered_any] <- 0
    x
  })
}

logit_work_references <- c(commute_frequency = "less_than_weekly",
                           remote_work = "less_than_weekly", commute_distance = "tertile_1")

recode_logit_travel <- function(data, inputs = list(), breaks = list(), work_reference = logit_work_references,
                               sources = logit_variable_sources()) {
  work_status <- data$iv_working_or_studying
  if (is.null(work_status)) {
    work_status <- recode_work(data, diagnostic_rows = NULL)$iv_working_or_studying
  }
  not_working <- work_status %in% 1

  apply_work_category <- function(x, name, levels) {
    reference <- work_reference[name]
    if (is.na(reference)) {
      x[not_working] <- "not_working_or_studying"
      levels <- c("not_working_or_studying", levels)
    } else {
      if (!reference %in% levels) {
        stop("Invalid working-status reference for ", name, ".", call. = FALSE)
      }
      # Unknown status is captured by the control; only known workers
      # can activate a travel dummy (including the missing-item dummy).
      x[!work_status %in% 2] <- reference
    }
    logit_category(x, levels)
  }

  frequency_levels <- c("less_than_weekly", "1_to_2_days", "3_plus_days")
  recency <- c("never", "not_last_30_days", "last_30_days")
  day_levels <- c("none", "1_to_2_days", "3_plus_days")
  commute_item <- sources$logit_commute_frequency$item
  remote_item <- sources$logit_remote_work$item
  ridehailing_item <- sources$logit_ridehailing$item
  ridehailing <- logit_q7_recency(data, sources$logit_ridehailing$grid)[[ridehailing_item]]

  data <- data %>%
    mutate(
      logit_commute_frequency = case_when(
        .data[[commute_item]] %in% 0:2 ~ "less_than_weekly",
        .data[[commute_item]] == 3 ~ "1_to_2_days",
        .data[[commute_item]] %in% 4:5 ~ "3_plus_days"
      ) %>% apply_work_category("commute_frequency", frequency_levels),
      logit_remote_work = case_when(
        .data[[remote_item]] %in% 0:2 ~ "less_than_weekly",
        .data[[remote_item]] == 3 ~ "1_to_2_days",
        .data[[remote_item]] %in% 4:5 ~ "3_plus_days"
      ) %>% apply_work_category("remote_work", frequency_levels),
      logit_ridehailing = case_when(
        ridehailing == 0 ~ "never",
        ridehailing == 1 ~ "not_last_30_days",
        ridehailing == 2 ~ "last_30_days"
      ) %>% logit_category(recency),
      .walking_days = suppressWarnings(as.numeric(as.character(.data[[sources$logit_walking$item]]))),
      logit_walking = case_when(
        .walking_days == 0 ~ "none",
        .walking_days %in% 1:2 ~ "1_to_2_days",
        .walking_days %in% 3:7 ~ "3_plus_days"
      ) %>% logit_category(day_levels),
      .bicycling_days = suppressWarnings(as.numeric(as.character(.data[[sources$logit_bicycling$item]]))),
      logit_bicycling = case_when(
        .bicycling_days == 0 ~ "none",
        .bicycling_days %in% 1:2 ~ "1_to_2_days",
        .bicycling_days %in% 3:7 ~ "3_plus_days"
      ) %>% logit_category(day_levels)
    ) %>%
    select(-.walking_days, -.bicycling_days)

  optional <- c("weekly_vmt", "commute_distance", "monthly_modes", "transit", "shared_mobility", "shopping")
  if (length(inputs) && (is.null(names(inputs)) || anyDuplicated(names(inputs)) || !all(names(inputs) %in% optional))) {
    stop("Invalid names in logit travel inputs.", call. = FALSE)
  }
  for (name in names(inputs)) {
    if (length(inputs[[name]]) != nrow(data) || !is.null(dim(inputs[[name]]))) {
      stop(name, " must contain one input value per row.", call. = FALSE)
    }
  }

  tertile_levels <- paste0("tertile_", 1:3)
  for (name in intersect(c("weekly_vmt", "commute_distance"), names(inputs))) {
    x <- inputs[[name]]
    cut_points <- breaks[[name]]
    if (!is.numeric(x) || !is.numeric(cut_points) || length(cut_points) != 2L ||
        !all(is.finite(cut_points)) || any(cut_points < 0) || diff(cut_points) <= 0 ||
        (name == "weekly_vmt" && cut_points[1] == 0)) {
      stop(name, " needs numeric values and two valid agreed cut points.", call. = FALSE)
    }
    x[!is.finite(x) | x < 0] <- NA_real_
    band <- as.character(cut(x, c(-Inf, cut_points, Inf), labels = tertile_levels))
    if (name == "weekly_vmt") {
      band[x %in% 0] <- "none"
      data$logit_weekly_vmt <- logit_category(band, c("none", tertile_levels))
    } else {
      data$logit_commute_distance <- apply_work_category(band, name, tertile_levels)
    }
  }

  if (!is.null(inputs$monthly_modes)) {
    mode_levels <- c("0_to_1", "2", "3_plus")
    n_modes <- inputs$monthly_modes
    band <- mode_levels[c(1L, 1L, 2L)[match(n_modes, 0:2)]]
    band[which(is.finite(n_modes) & n_modes >= 3 & n_modes == floor(n_modes))] <- "3_plus"
    data$logit_monthly_modes <- logit_category(band, mode_levels)
  }

  category_levels <- list(
    transit = c("less_than_monthly", "not_available", "monthly", "weekly_or_more"),
    shared_mobility = recency,
    shopping = c("none", "lower_frequency", "middle_frequency", "higher_frequency")
  )
  for (name in intersect(names(category_levels), names(inputs))) {
    data[[paste0("logit_", name)]] <- logit_category(inputs[[name]], category_levels[[name]])
  }
  data
}
