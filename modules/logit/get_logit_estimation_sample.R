# The common estimation sample of one model: eligible first-timers (and, for
# B2, consenters) with the outcome and predictors, after the missing rule of
# get_logit_missing_rule(). Factors get the base category of
# settings/variables.json. `population` names the eligibility column
# (eligible_logit_s5 for S5); the missing rule always comes from the main
# population, so only the sample changes.
get_logit_estimation_sample <- function(
  data,
  model,
  predictors,
  keep = rep(TRUE, nrow(data)),
  population = "eligible_logit"
) {
  outcomes <- CONFIG$LOGIT_SPECS$outcomes
  model <- match.arg(model, names(outcomes))
  outcome <- outcomes[[model]]
  columns <- c(outcome, predictors)
  eligible <- data[[population]] %in% TRUE & keep %in% TRUE
  if (model == "B2") {
    eligible <- eligible & data$C %in% TRUE
  }

  missing_rule <- get_logit_missing_rule(data, predictors)
  drop_missing <- missing_rule$variable[missing_rule$treatment == "drop (under threshold)"]
  zero_fill <- CONFIG$LOGIT_SPECS$zero_fill
  zero_fill <- zero_fill[names(zero_fill) %in% predictors]
  if (any(!zero_fill %in% predictors)) {
    stop(
      "Add the missing dummy for: ",
      paste(names(zero_fill)[!zero_fill %in% predictors], collapse = ", "),
      call. = FALSE
    )
  }

  values <- data[columns]
  values[predictors] <- lapply(predictors, function(variable) {
    x <- get_logit_predictor(values[[variable]], variable)
    if (is.logical(x) || is.character(x)) x <- factor(x)
    if (variable %in% drop_missing) x[x %in% "missing"] <- NA
    x
  })

  # A zero-filled predictor is 0 where missing, and its dummy marks those rows.
  for (variable in names(zero_fill)) {
    dummy <- zero_fill[[variable]]
    missing <- !is.finite(values[[variable]])
    stored <- as.vector(as.logical(haven::zap_labels(data[[dummy]])))
    if (anyNA(stored) || any(stored != missing)) {
      stop(
        dummy, " does not match the missing values of ", variable,
        ". Rebuild the database.",
        call. = FALSE
      )
    }
    values[[variable]][missing] <- 0
    values[[dummy]] <- factor(missing, levels = c(FALSE, TRUE))
  }

  under_threshold <- Reduce(
    `|`,
    lapply(values[drop_missing], is.na),
    rep(FALSE, nrow(values))
  )
  usable <- stats::complete.cases(values)
  for (x in values) {
    if (is.numeric(x)) usable <- usable & is.finite(x)
  }
  sample <- droplevels(values[eligible & usable, , drop = FALSE])
  if (!setequal(unique(sample[[outcome]]), c(FALSE, TRUE))) {
    stop(
      "Model ", model, " needs both outcome levels in its common estimation sample.",
      call. = FALSE
    )
  }

  # Base categories come from settings/variables.json: `base` is a code, and
  # the factor levels are the value labels of the database column.
  for (name in predictors) {
    definition <- get_variable_definitions_by_names(name)
    base <- if (length(definition)) definition[[1]]$base
    if (is.null(base) || !is.factor(sample[[name]])) next
    labels <- attr(data[[name]], "labels", exact = TRUE)
    # A recoded factor (the pooled channel in S3) keeps its own level order.
    if (is.null(labels)) next
    reference <- names(labels)[labels == base]
    if (!reference %in% sample[[name]]) {
      stop(
        "Model ", model, " has no ", reference, " observations for ", name,
        " in its common estimation sample.",
        call. = FALSE
      )
    }
    sample[[name]] <- stats::relevel(sample[[name]], ref = reference)
  }

  single_level <- vapply(
    sample[predictors],
    function(x) length(unique(x)) < 2L,
    logical(1)
  )
  if (any(single_level)) {
    stop(
      "Model ", model, " has constant predictors: ",
      paste(names(single_level)[single_level], collapse = ", "),
      call. = FALSE
    )
  }

  # The row masks serve aggregate sample-flow tables only.
  return(
    list(
      data = sample,
      outcome = outcome,
      eligible_n = sum(eligible),
      excluded_missing_n = sum(eligible & !usable),
      excluded_under_threshold_n = sum(eligible & under_threshold),
      missing_rule = missing_rule,
      eligible_rows = eligible,
      used_rows = eligible & usable
    )
  )
}
