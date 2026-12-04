# M2 sensitivity fits, each with the likelihood-ratio tests of the main
# models (all travel, and each travel group given the other two). S1: return
# redefined as starting the 2023 survey (A, B2). S2: complete travel
# information only (A). S3: OP vs pooled non-OP channel (A). S5: the 69 OP
# responses with gc = 5 put back (A). S4 (delivered invitations only) was
# dropped because there are no bounce records.
fit_logit_sensitivities <- function(data, controls, travel_groups) {
  channel <- CONFIG$LOGIT_SPECS$variables$channel
  travel <- unlist(travel_groups, use.names = FALSE)
  predictors <- c(channel, controls, travel)

  fit_m2 <- function(
    input,
    model,
    keep = rep(TRUE, nrow(input)),
    population = "eligible_logit"
  ) {
    tryCatch(
      {
        sample <- get_logit_estimation_sample(input, model, predictors, keep, population)
        fit <- fit_logit(sample, predictors)
        covariance <- compute_robust_covariance(fit)
        tests <- list(
          run_lr_test(fit, fit_logit(sample, setdiff(predictors, travel)), "All travel")
        )
        for (group in names(travel_groups)) {
          reduced <- fit_logit(sample, setdiff(predictors, travel_groups[[group]]))
          tests[[length(tests) + 1L]] <- run_lr_test(fit, reduced, group)
        }
        list(
          n = nrow(sample$data), events = sum(sample$data[[sample$outcome]]),
          log_likelihood = as.numeric(stats::logLik(fit)),
          marginal_effects_pp = adjust_p_values(compute_marginal_effects(fit, covariance), travel),
          likelihood_ratio_tests = do.call(rbind, tests)
        )
      },
      error = function(error) list(status = conditionMessage(error))
    )
  }

  consented <- data$eligible_logit %in% TRUE & data$C %in% TRUE
  needs_start <- consented & data$R %in% FALSE
  starts <- needs_start & data$D5 %in% TRUE
  s1 <- list(status = "Unavailable: some nonreturning consenters have unknown start status.")
  if (!any(needs_start & is.na(data$D5))) {
    redefine <- data
    redefine$R[starts] <- TRUE
    redefine$R_all[starts] <- TRUE
    s1 <- list(A = fit_m2(redefine, "A"), B2 = fit_m2(redefine, "B2"))
  }

  complete_travel <- Reduce(`&`, lapply(data[travel], function(x) {
    x <- convert_labelled_to_factor(x)
    !is.na(x) & !x %in% "missing"
  }))
  s2 <- list(A = fit_m2(data, "A", complete_travel))

  pooled <- data
  is_op <- convert_labelled_to_factor(data[[channel]]) == "OP"
  pooled[[channel]] <- factor(
    ifelse(is_op, "OP", "Non-OP"),
    levels = c("OP", "Non-OP")
  )
  s3 <- list(A = fit_m2(pooled, "A"))

  s5 <- list(A = fit_m2(data, "A", population = "eligible_logit_s5"))

  list(S1 = s1, S2 = s2, S3 = s3, S5 = s5)
}
