# Material for Table 6 (instructions §5.2): the M2 results of every model set
# against the pre-specified predictions (CONFIG$LOGIT_SPECS$predictions).
# `detail` has one row per model and level of each measure of a predicted
# group: the average marginal effect and its 95% interval, the predicted
# sign, whether the effect has that sign and whether the interval excludes
# 0, and per measure whether the point estimates run from the base (0)
# through the levels in the predicted direction. `summary` has one line per
# group and model with the group's likelihood-ratio test and those counts.
# Built from the logit result object only; no data are read.
get_prediction_comparison_table <- function(result) {
  predictions <- CONFIG$LOGIT_SPECS$predictions
  no_prediction <- CONFIG$LOGIT_SPECS$no_prediction_levels
  travel <- CONFIG$LOGIT_SPECS$variables$travel
  models <- names(result$models)

  detail <- list()
  for (group in names(predictions)) {
    direction <- predictions[[group]]$sign
    for (variable in travel[[group]]) {
      for (model in models) {
        fit <- result$models[[model]]
        terms <- get_coefficient_terms(fit)
        k <- which(terms$variable == variable)
        ame <- fit$marginal_effects_pp[k, , drop = FALSE]
        predicted <- ifelse(terms$level[k] %in% no_prediction, NA_real_, direction)
        # Levels with a prediction, in factor order, from the base at 0.
        ordered_values <- c(0, direction * ame$estimate[!is.na(predicted)])
        detail[[length(detail) + 1L]] <- data.frame(
          group,
          variable,
          level = terms$level[k],
          base = terms$base[k],
          model,
          predicted_sign = predicted,
          ame = ame$estimate,
          conf_low = ame$conf_low,
          conf_high = ame$conf_high,
          as_predicted = ifelse(is.na(predicted), NA, sign(ame$estimate) == predicted),
          excludes_zero = ame$conf_low > 0 | ame$conf_high < 0,
          ordered_as_predicted = length(ordered_values) > 1 && all(diff(ordered_values) > 0)
        )
      }
    }
  }
  detail <- do.call(rbind, detail)

  summary <- list()
  for (group in names(predictions)) {
    for (model in models) {
      d <- detail[detail$group == group & detail$model == model & !is.na(detail$predicted_sign), ]
      tests <- result$models[[model]]$likelihood_ratio_tests
      k <- match(group, tests$comparison)
      measures <- unique(d[, c("variable", "ordered_as_predicted")])
      summary[[length(summary) + 1L]] <- data.frame(
        group,
        model,
        predicted_sign = predictions[[group]]$sign,
        stronger_in = predictions[[group]]$stronger_in,
        lr_statistic = tests$statistic[k],
        lr_df = tests$df[k],
        lr_p_value = tests$p_value[k],
        levels = nrow(d),
        as_predicted = sum(d$as_predicted),
        excludes_zero = sum(d$excludes_zero),
        excludes_zero_as_predicted = sum(d$excludes_zero & d$as_predicted),
        measures = nrow(measures),
        measures_ordered = sum(measures$ordered_as_predicted)
      )
    }
  }

  return(list(summary = do.call(rbind, summary), detail = detail))
}
