fit_logit_sensitivities <- function(data, controls, travel_groups) {
  channel <- "logit_channel"
  travel <- unlist(travel_groups, use.names = FALSE)
  predictors <- c(channel, controls, travel)
  logit_require_columns(data, c(predictors, "logit_first_time", "C", "R", "R_all", "D4", "D5"))

  fit_m2 <- function(input, model, keep = rep(TRUE, nrow(input))) {
    tryCatch({
      sample <- get_logit_estimation_sample(input, model, predictors, keep)
      fit <- fit_logit(sample, predictors)
      covariance <- logit_robust_covariance(fit)
      list(
        n = nrow(sample$data), events = sum(sample$data[[sample$outcome]]),
        log_likelihood = as.numeric(stats::logLik(fit)),
        marginal_effects_pp = logit_marginal_effects(fit, covariance)
      )
    }, error = function(error) list(status = conditionMessage(error)))
  }

  consented <- logit_eligible_rows(data) & data$C %in% TRUE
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
    x <- logit_factor(x)
    !is.na(x) & !x %in% "missing"
  }))
  s2 <- list(A = fit_m2(data, "A", complete_travel))

  pooled <- data
  pooled[[channel]] <- factor(ifelse(logit_factor(data[[channel]]) == "OP", "OP", "Non-OP"),
                              levels = c("OP", "Non-OP"))
  s3 <- list(A = fit_m2(pooled, "A"))

  s4 <- list(status = "Unavailable: bounce records are incomplete for consenters.")
  if (!any(consented & is.na(data$D4))) {
    s4 <- list(B2 = fit_m2(data, "B2", data$D4 %in% FALSE))
  }
  list(S1 = s1, S2 = s2, S3 = s3, S4 = s4)
}
