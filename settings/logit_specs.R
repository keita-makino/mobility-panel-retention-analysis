logit_specs <- list(
  # Outcome of each model.
  outcomes = c(
    A = "R_all",
    B1 = "C",
    B2 = "R"
  ),
  models = c("A", "B1", "B2"),
  # OP had no consent decision, so B1 uses convenience and mail-online only,
  # with mail-online as the base channel (the committee's item 7). A model
  # not named here uses every channel and the base in settings/variables.json.
  channels = list(B1 = c("Convenience", "Mail-online")),
  base = list(B1 = c(logit_channel = "Mail-online")),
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
  # Pre-specified predictions (instructions §4.3 and §5.2) for Table 6: the
  # sign of every level of a group's measures against the base, and the
  # model where the association should be stronger. Group O has none, and
  # neither have the levels in no_prediction_levels.
  predictions = list(
    V = list(sign = -1, stronger_in = "B1"),
    S = list(sign = 1, stronger_in = "B2")
  ),
  no_prediction_levels = c("missing", "not_available"),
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
