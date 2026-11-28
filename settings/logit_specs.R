logit_specs <- list(
  # Outcome of each model. B1 waits for the committee, so only A and B2 run.
  outcomes = c(
    A = "R_all",
    B1 = "C",
    B2 = "R"
  ),
  models = c("A", "B2"),
  variables = list(
    channel = "logit_channel",
    controls = c(
      "iv_age",
      "iv_gender",
      "iv_education",
      "iv_children",
      "iv_working_or_studying",
      "logit_income",
      "iv_neighborhood"
    ),
    travel = list(
      V = c(
        "logit_weekly_vmt",
        "logit_commute_frequency",
        "logit_commute_distance"
      ),
      S = c(
        "logit_monthly_modes",
        "logit_transit",
        "logit_ridehailing",
        "logit_shared_mobility"
      ),
      O = c(
        "logit_remote_work",
        "logit_shopping",
        "logit_walking",
        "logit_bicycling"
      )
    )
  ),
  # Dummies that only known workers or students can activate.
  worker_only = c(
    "logit_commute_frequency",
    "logit_remote_work",
    "logit_commute_distance"
  ),
  # A predictor named here is set to 0 when missing and enters with its 0/1
  # missing dummy, so no case is dropped.
  zero_fill = c(logit_income = "logit_income_missing"),
  # A predictor with under this share missing drops those cases from every
  # model; at or above it, the predictor keeps its "missing" category.
  missing_threshold = 0.01
)
