model_specs_hard <- list(
  family = "reflective",
  type = "iclv_full",
  nCores = 4L,
  variables = list(
    dv = c("dv_retention"),
    fixed_ivs = c(
      "iv_age",
      "iv_gender",
      "iv_income",
      "iv_education",
      "iv_children",
      "iv_working_or_studying",
      "iv_distribution"
    ),
    flex_ivs = c(
      "iv_neighborhood",
      "iv_commute_frequency",
      "iv_remote_work_frequency",
      "iv_ldt",
      "iv_ridehailing",
      "iv_leisure_bus",
      "iv_leisure_rail",
      "iv_walk_days",
      "iv_bike_days",
      "iv_online_shopping_non_grocery",
      "iv_online_shopping_grocery"
    ),
    attitudinal_indicators = c(
      "att_01",
      "att_02",
      "att_03",
      "att_04",
      "att_05",
      "att_06",
      "att_07",
      "att_08",
      "att_09",
      "att_11",
      "att_12",
      "att_13",
      "att_14",
      "att_15",
      "att_16",
      "att_17",
      "att_18",
      "att_19",
      "att_20",
      "att_21",
      "att_22",
      "att_24",
      "att_25",
      "att_26",
      "att_27",
      "att_28",
      "att_29",
      "att_30"
    ),
    engagement_indicators = c(
      "eng_speeder_score",
      "eng_survey_sentiment",
      "eng_transport_mention",
      "eng_reparticipation",
      "eng_altruistic",
      "eng_comment",
      "eng_c_matrix_low_variance",
      "eng_late_trap"
    ),
    interaction_main = c(
      "iv_neighborhood",
      "iv_commute_frequency",
      "iv_remote_work_frequency",
      "iv_ldt",
      "iv_ridehailing",
      "iv_leisure_bus",
      "iv_leisure_rail",
      "iv_walk_days",
      "iv_bike_days",
      "iv_online_shopping_non_grocery",
      "iv_online_shopping_grocery"
    ),
    interaction_prod = c("iv_distribution"),
    structural_ivs = c(
      "iv_age",
      "iv_gender",
      "iv_income",
      "iv_education",
      "iv_children",
      "iv_working_or_studying",
      "iv_distribution",
      "iv_neighborhood",
      "iv_commute_frequency",
      "iv_remote_work_frequency",
      "iv_ldt",
      "iv_ridehailing",
      "iv_leisure_bus",
      "iv_leisure_rail",
      "iv_walk_days",
      "iv_bike_days",
      "iv_online_shopping_non_grocery",
      "iv_online_shopping_grocery"
    )
  ),
  pca = list(
    attitudinal = list(
      dim = 5,
      rotation = "varimax",
      loadings_threshold = 0.3
    ),
    engagement = list(
      dim = 1,
      rotation = "varimax",
      loadings_threshold = 0.3
    )
  ),
  structural = list(
    significance_threshold = 0.0001,
    require_sign_consistency = FALSE,
    effect_threshold = NULL
  )
)
