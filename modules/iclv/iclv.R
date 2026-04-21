apollo_initialise()

output_dir <- "dist/iclv_formative/202604192038"

if (!dir.exists(output_dir)) {
  dir.create(output_dir, recursive = TRUE)
}

apollo_control <- list(
  modelName = "iclv_model_formative",
  modelDescr = "Formative ICLV (MIMIC): travel behaviors as causal indicators of 2 LVs",
  indivID = "meta_response_id",
  outputDirectory = output_dir,
  nCores = 4,
  analyticGrad = FALSE
)

pca_result_att = run_pca(
  database %>%
    select(
      meta_response_id,
      starts_with("att_")
    ),
  target_dim = CONFIG$ICLV_SPECS$pca$attitudinal$dim,
  output_dir,
  prefix = "attitudinal"
)

database_with_scores <- database %>%
  left_join(pca_result_att$scores, by = "meta_response_id")

structural_regression(
  database_with_scores,
  output_dir,
  c(
    "RC1",
    "RC2",
    "RC3",
    "RC4",
    "RC5",
    "ind_comment",
    "ind_speeder_score"
  )
)

# ---------------------------------------------------------------------------
# Parameters
# ---------------------------------------------------------------------------

apollo_beta <- c(
  asc = 0,

  # Fixed IVs -> utility
  b_iv_age_1 = 0,
  b_iv_age_3 = 0,
  b_iv_gender_2 = 0,
  b_iv_income = 0,
  b_iv_education_1 = 0,
  b_iv_education_3 = 0,
  b_iv_children_2 = 0,
  b_iv_distribution_2 = 0,
  b_iv_distribution_3 = 0,
  b_iv_distribution_4 = 0,

  # Latent variables -> utility
  l_lv1 = 0,
  l_lv2 = 0,
  l_lv3 = 0,
  l_lv4 = 0,
  l_lv5 = 0,
  l_eng = 0,

  # LV x distribution interactions -> utility
  l_lv1_x_iv_distribution_2 = 0,
  l_lv1_x_iv_distribution_3 = 0,
  l_lv1_x_iv_distribution_4 = 0,
  l_lv2_x_iv_distribution_2 = 0,
  l_lv2_x_iv_distribution_3 = 0,
  l_lv2_x_iv_distribution_4 = 0,
  l_lv3_x_iv_distribution_2 = 0,
  l_lv3_x_iv_distribution_3 = 0,
  l_lv3_x_iv_distribution_4 = 0,
  l_lv4_x_iv_distribution_2 = 0,
  l_lv4_x_iv_distribution_3 = 0,
  l_lv4_x_iv_distribution_4 = 0,
  l_lv5_x_iv_distribution_2 = 0,
  l_lv5_x_iv_distribution_3 = 0,
  l_lv5_x_iv_distribution_4 = 0,
  l_eng_x_iv_distribution_2 = 0,
  l_eng_x_iv_distribution_3 = 0,
  l_eng_x_iv_distribution_4 = 0,

  # Structural equation
  a_a1_iv_age_1 = 0,
  a_a1_iv_age_3 = 0,
  a_a1_iv_bike_days_2 = 0,
  a_a1_iv_commute_frequency = 0,
  a_a1_iv_distribution_2 = 0,
  a_a1_iv_distribution_3 = 0,
  a_a1_iv_distribution_4 = 0,
  a_a1_iv_education_1 = 0,
  a_a1_iv_education_3 = 0,
  a_a1_iv_gender_2 = 0,
  a_a1_iv_leisure_bus_1 = 0,
  a_a1_iv_leisure_bus_3 = 0,
  a_a1_iv_neighborhood_2 = 0,
  a_a1_iv_neighborhood_3 = 0,
  a_a1_iv_online_shopping_grocery_2 = 0,
  a_a1_iv_online_shopping_grocery_3 = 0,
  a_a2_iv_children_2 = 0,
  a_a2_iv_distribution_2 = 0,
  a_a2_iv_distribution_3 = 0,
  a_a2_iv_distribution_4 = 0,
  a_a2_iv_neighborhood_2 = 0,
  a_a2_iv_neighborhood_3 = 0,
  a_a2_iv_online_shopping_grocery_2 = 0,
  a_a2_iv_online_shopping_grocery_3 = 0,
  a_a2_iv_ridehailing_2 = 0,
  a_a2_iv_ridehailing_3 = 0,
  a_a3_iv_bike_days_2 = 0,
  a_a3_iv_distribution_2 = 0,
  a_a3_iv_distribution_3 = 0,
  a_a3_iv_distribution_4 = 0,
  a_a3_iv_online_shopping_grocery_2 = 0,
  a_a3_iv_online_shopping_grocery_3 = 0,
  a_a3_iv_walk_days_2 = 0,
  a_a4_iv_commute_frequency = 0,
  a_a4_iv_distribution_2 = 0,
  a_a4_iv_distribution_3 = 0,
  a_a4_iv_distribution_4 = 0,
  a_a4_iv_neighborhood_2 = 0,
  a_a4_iv_neighborhood_3 = 0,
  a_a4_iv_remote_work_frequency = 0,
  a_a5_iv_bike_days_2 = 0,
  a_a5_iv_distribution_2 = 0,
  a_a5_iv_distribution_3 = 0,
  a_a5_iv_distribution_4 = 0,
  a_a5_iv_gender_2 = 0,
  a_a5_iv_income = 0,
  a_a5_iv_neighborhood_2 = 0,
  a_a5_iv_neighborhood_3 = 0,
  a_ae_iv_bike_days_2 = 0,
  a_ae_iv_distribution_2 = 0,
  a_ae_iv_distribution_3 = 0,
  a_ae_iv_distribution_4 = 0,
  a_ae_iv_income = 0,
  a_ae_iv_leisure_bus_1 = 0,
  a_ae_iv_leisure_bus_3 = 0,
  a_ae_iv_ridehailing_2 = 0,
  a_ae_iv_ridehailing_3 = 0,

  # Measurement equation (attitudes)
  d_att_01_2 = 1,
  d_att_02_4 = 1,
  d_att_03_3 = 1,
  d_att_04_1 = 1,
  d_att_05_3 = 1,
  d_att_06_1 = 1,
  d_att_07_5 = 1,
  d_att_08_3 = 1,
  d_att_09_5 = 1,
  d_att_11_1 = 1,
  d_att_12_3 = 1,
  d_att_13_4 = 1,
  d_att_14_5 = 1,
  d_att_15_4 = 1,
  d_att_16_5 = 1,
  d_att_17_4 = 1,
  d_att_18_1 = 1,
  d_att_19_2 = 1,
  d_att_20_2 = 1,
  d_att_21_5 = 1,
  d_att_22_4 = 1,
  d_att_24_2 = 1,
  d_att_25_2 = 1,
  d_att_26_2 = 1,
  d_att_27_1 = 1,
  d_att_28_1 = 1,
  d_att_29_5 = 1,
  d_att_30_3 = 1,
  s_att_01_2 = 1,
  s_att_02_4 = 1,
  s_att_03_3 = 1,
  s_att_04_1 = 1,
  s_att_05_3 = 1,
  s_att_06_1 = 1,
  s_att_07_5 = 1,
  s_att_08_3 = 1,
  s_att_09_5 = 1,
  s_att_11_1 = 1,
  s_att_12_3 = 1,
  s_att_13_4 = 1,
  s_att_14_5 = 1,
  s_att_15_4 = 1,
  s_att_16_5 = 1,
  s_att_17_4 = 1,
  s_att_18_1 = 1,
  s_att_19_2 = 1,
  s_att_20_2 = 1,
  s_att_21_5 = 1,
  s_att_22_4 = 1,
  s_att_24_2 = 1,
  s_att_25_2 = 1,
  s_att_26_2 = 1,
  s_att_27_1 = 1,
  s_att_28_1 = 1,
  s_att_29_5 = 1,
  s_att_30_3 = 1,

  # Measurement equation (engagement)
  d_eng_comment = 1,
  t_eng_comment = 0,
  d_eng_speeder_score = 1,
  s_eng_speeder_score = 1,
  # d_eng_altruistic = 1,
  # t_eng_altruistic = 0,
  d_eng_transport_mention = 1,
  t_eng_transport_mention_1 = -1,
  t_eng_transport_mention_2 = 1,
  # d_eng_reparticipation = 1,
  # t_eng_reparticipation_1 = -1,
  # t_eng_reparticipation_2 = 1,
  d_eng_sentiment = 1,
  s_eng_sentiment = 1
)

apollo_fixed <- c(
  "t_eng_comment"
)

# ---------------------------------------------------------------------------
# Draws for LVs (one per LV)
# ---------------------------------------------------------------------------
apollo_draws <- list(
  interDrawsType = "mlhs",
  interNDraws = 100,
  interUnifDraws = c(),
  interNormDraws = c("n_1", "n_2", "n_3", "n_4", "n_5", "n_e"),
  intraDrawsType = "",
  intraNDraws = 0,
  intraUnifDraws = c(),
  intraNormDraws = c()
)

# ---------------------------------------------------------------------------
# LV structural equations — formative: travel behaviors -> LV
# n_k is the structural residual (unexplained variance in LV)
# ---------------------------------------------------------------------------
apollo_randCoeff <- function(apollo_beta, apollo_inputs) {
  randcoeff <- list()

  randcoeff[["lv_1"]] <- n_1 +
    a_a1_iv_age_1 * (iv_age == 1) +
    a_a1_iv_age_3 * (iv_age == 3) +
    a_a1_iv_bike_days_2 * (iv_bike_days == 2) +
    a_a1_iv_commute_frequency * iv_commute_frequency +
    a_a1_iv_distribution_2 * (iv_distribution == 2) +
    a_a1_iv_distribution_3 * (iv_distribution == 3) +
    a_a1_iv_distribution_4 * (iv_distribution == 4) +
    a_a1_iv_education_1 * (iv_education == 1) +
    a_a1_iv_education_3 * (iv_education == 3) +
    a_a1_iv_gender_2 * (iv_gender == 2) +
    a_a1_iv_leisure_bus_1 * (iv_leisure_bus == 1) +
    a_a1_iv_leisure_bus_3 * (iv_leisure_bus == 3) +
    a_a1_iv_neighborhood_2 * (iv_neighborhood == 2) +
    a_a1_iv_neighborhood_3 * (iv_neighborhood == 3) +
    a_a1_iv_online_shopping_grocery_2 * (iv_online_shopping_grocery == 2) +
    a_a1_iv_online_shopping_grocery_3 * (iv_online_shopping_grocery == 3)

  randcoeff[["lv_2"]] <- n_2 +
    a_a2_iv_children_2 * (iv_children == 2) +
    a_a2_iv_distribution_2 * (iv_distribution == 2) +
    a_a2_iv_distribution_3 * (iv_distribution == 3) +
    a_a2_iv_distribution_4 * (iv_distribution == 4) +
    a_a2_iv_neighborhood_2 * (iv_neighborhood == 2) +
    a_a2_iv_neighborhood_3 * (iv_neighborhood == 3) +
    a_a2_iv_online_shopping_grocery_2 * (iv_online_shopping_grocery == 2) +
    a_a2_iv_online_shopping_grocery_3 * (iv_online_shopping_grocery == 3) +
    a_a2_iv_ridehailing_2 * (iv_ridehailing == 2) +
    a_a2_iv_ridehailing_3 * (iv_ridehailing == 3)

  randcoeff[["lv_3"]] <- n_3 +
    a_a3_iv_bike_days_2 * (iv_bike_days == 2) +
    a_a3_iv_distribution_2 * (iv_distribution == 2) +
    a_a3_iv_distribution_3 * (iv_distribution == 3) +
    a_a3_iv_distribution_4 * (iv_distribution == 4) +
    a_a3_iv_online_shopping_grocery_2 * (iv_online_shopping_grocery == 2) +
    a_a3_iv_online_shopping_grocery_3 * (iv_online_shopping_grocery == 3) +
    a_a3_iv_walk_days_2 * (iv_walk_days == 2)

  randcoeff[["lv_4"]] <- n_4 +
    a_a4_iv_commute_frequency * iv_commute_frequency +
    a_a4_iv_distribution_2 * (iv_distribution == 2) +
    a_a4_iv_distribution_3 * (iv_distribution == 3) +
    a_a4_iv_distribution_4 * (iv_distribution == 4) +
    a_a4_iv_neighborhood_2 * (iv_neighborhood == 2) +
    a_a4_iv_neighborhood_3 * (iv_neighborhood == 3) +
    a_a4_iv_remote_work_frequency * iv_remote_work_frequency

  randcoeff[["lv_5"]] <- n_5 +
    a_a5_iv_bike_days_2 * (iv_bike_days == 2) +
    a_a5_iv_distribution_2 * (iv_distribution == 2) +
    a_a5_iv_distribution_3 * (iv_distribution == 3) +
    a_a5_iv_distribution_4 * (iv_distribution == 4) +
    a_a5_iv_gender_2 * (iv_gender == 2) +
    a_a5_iv_income * iv_income +
    a_a5_iv_neighborhood_2 * (iv_neighborhood == 2) +
    a_a5_iv_neighborhood_3 * (iv_neighborhood == 3)

  randcoeff[["lv_e"]] <- n_e +
    a_ae_iv_bike_days_2 * (iv_bike_days == 2) +
    a_ae_iv_distribution_2 * (iv_distribution == 2) +
    a_ae_iv_distribution_3 * (iv_distribution == 3) +
    a_ae_iv_distribution_4 * (iv_distribution == 4) +
    a_ae_iv_income * iv_income +
    a_ae_iv_leisure_bus_1 * (iv_leisure_bus == 1) +
    a_ae_iv_leisure_bus_3 * (iv_leisure_bus == 3) +
    a_ae_iv_ridehailing_2 * (iv_ridehailing == 2) +
    a_ae_iv_ridehailing_3 * (iv_ridehailing == 3)

  return(randcoeff)
}

apollo_inputs <- apollo_validateInputs()

# ---------------------------------------------------------------------------
# Probabilities
# ---------------------------------------------------------------------------
apollo_probabilities <- function(
  apollo_beta,
  apollo_inputs,
  functionality = "estimate"
) {
  apollo_attach(apollo_beta, apollo_inputs)
  on.exit(apollo_detach(apollo_beta, apollo_inputs))

  P <- list()

  # Measurement model: att_* -> lv_1
  P[["att_04"]] <- apollo_normalDensity(
    list(
      outcomeNormal = att_04,
      xNormal = d_att_04_1 * lv_1,
      mu = 0,
      sigma = s_att_04_1
    ),
    functionality
  )
  P[["att_06"]] <- apollo_normalDensity(
    list(
      outcomeNormal = att_06,
      xNormal = d_att_06_1 * lv_1,
      mu = 0,
      sigma = s_att_06_1
    ),
    functionality
  )
  P[["att_11"]] <- apollo_normalDensity(
    list(
      outcomeNormal = att_11,
      xNormal = d_att_11_1 * lv_1,
      mu = 0,
      sigma = s_att_11_1
    ),
    functionality
  )
  P[["att_18"]] <- apollo_normalDensity(
    list(
      outcomeNormal = att_18,
      xNormal = d_att_18_1 * lv_1,
      mu = 0,
      sigma = s_att_18_1
    ),
    functionality
  )
  P[["att_27"]] <- apollo_normalDensity(
    list(
      outcomeNormal = att_27,
      xNormal = d_att_27_1 * lv_1,
      mu = 0,
      sigma = s_att_27_1
    ),
    functionality
  )
  P[["att_28"]] <- apollo_normalDensity(
    list(
      outcomeNormal = att_28,
      xNormal = d_att_28_1 * lv_1,
      mu = 0,
      sigma = s_att_28_1
    ),
    functionality
  )

  # Measurement model: att_* -> lv_2
  P[["att_01"]] <- apollo_normalDensity(
    list(
      outcomeNormal = att_01,
      xNormal = d_att_01_2 * lv_2,
      mu = 0,
      sigma = s_att_01_2
    ),
    functionality
  )
  P[["att_19"]] <- apollo_normalDensity(
    list(
      outcomeNormal = att_19,
      xNormal = d_att_19_2 * lv_2,
      mu = 0,
      sigma = s_att_19_2
    ),
    functionality
  )
  P[["att_20"]] <- apollo_normalDensity(
    list(
      outcomeNormal = att_20,
      xNormal = d_att_20_2 * lv_2,
      mu = 0,
      sigma = s_att_20_2
    ),
    functionality
  )
  P[["att_24"]] <- apollo_normalDensity(
    list(
      outcomeNormal = att_24,
      xNormal = d_att_24_2 * lv_2,
      mu = 0,
      sigma = s_att_24_2
    ),
    functionality
  )
  P[["att_25"]] <- apollo_normalDensity(
    list(
      outcomeNormal = att_25,
      xNormal = d_att_25_2 * lv_2,
      mu = 0,
      sigma = s_att_25_2
    ),
    functionality
  )
  P[["att_26"]] <- apollo_normalDensity(
    list(
      outcomeNormal = att_26,
      xNormal = d_att_26_2 * lv_2,
      mu = 0,
      sigma = s_att_26_2
    ),
    functionality
  )

  # Measurement model: att_* -> lv_3
  P[["att_03"]] <- apollo_normalDensity(
    list(
      outcomeNormal = att_03,
      xNormal = d_att_03_3 * lv_3,
      mu = 0,
      sigma = s_att_03_3
    ),
    functionality
  )
  P[["att_05"]] <- apollo_normalDensity(
    list(
      outcomeNormal = att_05,
      xNormal = d_att_05_3 * lv_3,
      mu = 0,
      sigma = s_att_05_3
    ),
    functionality
  )
  P[["att_08"]] <- apollo_normalDensity(
    list(
      outcomeNormal = att_08,
      xNormal = d_att_08_3 * lv_3,
      mu = 0,
      sigma = s_att_08_3
    ),
    functionality
  )
  P[["att_12"]] <- apollo_normalDensity(
    list(
      outcomeNormal = att_12,
      xNormal = d_att_12_3 * lv_3,
      mu = 0,
      sigma = s_att_12_3
    ),
    functionality
  )
  P[["att_30"]] <- apollo_normalDensity(
    list(
      outcomeNormal = att_30,
      xNormal = d_att_30_3 * lv_3,
      mu = 0,
      sigma = s_att_30_3
    ),
    functionality
  )

  # Measurement model: att_* -> lv_4
  P[["att_02"]] <- apollo_normalDensity(
    list(
      outcomeNormal = att_02,
      xNormal = d_att_02_4 * lv_4,
      mu = 0,
      sigma = s_att_02_4
    ),
    functionality
  )
  P[["att_13"]] <- apollo_normalDensity(
    list(
      outcomeNormal = att_13,
      xNormal = d_att_13_4 * lv_4,
      mu = 0,
      sigma = s_att_13_4
    ),
    functionality
  )
  P[["att_15"]] <- apollo_normalDensity(
    list(
      outcomeNormal = att_15,
      xNormal = d_att_15_4 * lv_4,
      mu = 0,
      sigma = s_att_15_4
    ),
    functionality
  )
  P[["att_17"]] <- apollo_normalDensity(
    list(
      outcomeNormal = att_17,
      xNormal = d_att_17_4 * lv_4,
      mu = 0,
      sigma = s_att_17_4
    ),
    functionality
  )
  P[["att_22"]] <- apollo_normalDensity(
    list(
      outcomeNormal = att_22,
      xNormal = d_att_22_4 * lv_4,
      mu = 0,
      sigma = s_att_22_4
    ),
    functionality
  )

  # Measurement model: att_* -> lv_5
  P[["att_07"]] <- apollo_normalDensity(
    list(
      outcomeNormal = att_07,
      xNormal = d_att_07_5 * lv_5,
      mu = 0,
      sigma = s_att_07_5
    ),
    functionality
  )
  P[["att_09"]] <- apollo_normalDensity(
    list(
      outcomeNormal = att_09,
      xNormal = d_att_09_5 * lv_5,
      mu = 0,
      sigma = s_att_09_5
    ),
    functionality
  )
  P[["att_14"]] <- apollo_normalDensity(
    list(
      outcomeNormal = att_14,
      xNormal = d_att_14_5 * lv_5,
      mu = 0,
      sigma = s_att_14_5
    ),
    functionality
  )
  P[["att_16"]] <- apollo_normalDensity(
    list(
      outcomeNormal = att_16,
      xNormal = d_att_16_5 * lv_5,
      mu = 0,
      sigma = s_att_16_5
    ),
    functionality
  )
  P[["att_21"]] <- apollo_normalDensity(
    list(
      outcomeNormal = att_21,
      xNormal = d_att_21_5 * lv_5,
      mu = 0,
      sigma = s_att_21_5
    ),
    functionality
  )
  P[["att_29"]] <- apollo_normalDensity(
    list(
      outcomeNormal = att_29,
      xNormal = d_att_29_5 * lv_5,
      mu = 0,
      sigma = s_att_29_5
    ),
    functionality
  )

  # Measurement model: engagement indicators -> lv_e
  P[["eng_comment"]] <- apollo_ol(
    list(
      componentName = "eng_comment",
      outcomeOrdered = ind_comment + 1L,
      V = d_eng_comment * lv_e,
      tau = list(t_eng_comment)
    ),
    functionality
  )

  P[["eng_speeder_score"]] <- apollo_normalDensity(
    list(
      outcomeNormal = ind_speeder_score,
      xNormal = d_eng_speeder_score * lv_e,
      mu = 0,
      sigma = s_eng_speeder_score
    ),
    functionality
  )

  # eng_altruistic_safe = ind_altruistic
  # eng_altruistic_safe[is.na(eng_altruistic_safe)] <- 1L
  # eng_altruistic_mask <- as.numeric(!is.na(ind_altruistic))
  # eng_altruistic_ol <- apollo_ol(
  #   list(
  #     componentName = "eng_altruistic",
  #     outcomeOrdered = eng_altruistic_safe,
  #     V = d_eng_altruistic * lv_e,
  #     tau = list(t_eng_altruistic)
  #   ),
  #   functionality
  # )
  # P[["eng_altruistic"]] <- eng_altruistic_ol *
  #   eng_altruistic_mask +
  #   (1 - eng_altruistic_mask)

  eng_transport_safe <- ind_transport_mention
  eng_transport_safe[is.na(eng_transport_safe)] <- 1L
  eng_transport_mask <- as.numeric(!is.na(ind_transport_mention))
  eng_transport_ol <- apollo_ol(
    list(
      componentName = "eng_transport_mention",
      outcomeOrdered = eng_transport_safe,
      V = d_eng_transport_mention * lv_e,
      tau = list(t_eng_transport_mention_1, t_eng_transport_mention_2)
    ),
    functionality
  )
  P[["eng_transport_mention"]] <- eng_transport_ol *
    eng_transport_mask +
    (1 - eng_transport_mask)

  # # ind_reparticipation levels -1/0/1 recoded to 1/2/3 for apollo_ol
  # eng_reparticipation_safe[is.na(eng_reparticipation_safe)] <- 1L
  # eng_reparticipation_mask <- as.numeric(!is.na(ind_reparticipation))
  # eng_reparticipation_ol <- apollo_ol(
  #   list(
  #     componentName = "eng_reparticipation",
  #     outcomeOrdered = eng_reparticipation_safe,
  #     V = d_eng_reparticipation * lv_e,
  #     tau = list(t_eng_reparticipation_1, t_eng_reparticipation_2)
  #   ),
  #   functionality
  # )
  # P[["eng_reparticipation"]] <- eng_reparticipation_ol * eng_reparticipation_mask + (1 - eng_reparticipation_mask)

  eng_sentiment_safe <- ind_survey_sentiment
  eng_sentiment_safe[is.na(eng_sentiment_safe)] <- 0
  eng_sentiment_mask <- as.numeric(!is.na(ind_survey_sentiment))
  P[["eng_sentiment"]] <- apollo_normalDensity(
    list(
      outcomeNormal = eng_sentiment_safe,
      xNormal = d_eng_sentiment * lv_e,
      mu = 0,
      sigma = s_eng_sentiment
    ),
    functionality
  ) *
    eng_sentiment_mask +
    (1 - eng_sentiment_mask)

  # Choice model (MNL: attrition vs. retention)
  V <- list()
  V[["attrition"]] <- 0
  V[["retention"]] <- asc +
    b_iv_age_1 * (iv_age == 1) +
    b_iv_age_3 * (iv_age == 3) +
    b_iv_gender_2 * (iv_gender == 2) +
    b_iv_income * iv_income +
    b_iv_education_1 * (iv_education == 1) +
    b_iv_education_3 * (iv_education == 3) +
    b_iv_children_2 * (iv_children == 2) +
    b_iv_distribution_2 * (iv_distribution == 2) +
    b_iv_distribution_3 * (iv_distribution == 3) +
    b_iv_distribution_4 * (iv_distribution == 4) +
    l_lv1 * lv_1 +
    l_lv1_x_iv_distribution_2 * lv_1 * (iv_distribution == 2) +
    l_lv1_x_iv_distribution_3 * lv_1 * (iv_distribution == 3) +
    l_lv1_x_iv_distribution_4 * lv_1 * (iv_distribution == 4) +
    l_lv2 * lv_2 +
    l_lv2_x_iv_distribution_2 * lv_2 * (iv_distribution == 2) +
    l_lv2_x_iv_distribution_3 * lv_2 * (iv_distribution == 3) +
    l_lv2_x_iv_distribution_4 * lv_2 * (iv_distribution == 4) +
    l_lv3 * lv_3 +
    l_lv3_x_iv_distribution_2 * lv_3 * (iv_distribution == 2) +
    l_lv3_x_iv_distribution_3 * lv_3 * (iv_distribution == 3) +
    l_lv3_x_iv_distribution_4 * lv_3 * (iv_distribution == 4) +
    l_lv4 * lv_4 +
    l_lv4_x_iv_distribution_2 * lv_4 * (iv_distribution == 2) +
    l_lv4_x_iv_distribution_3 * lv_4 * (iv_distribution == 3) +
    l_lv4_x_iv_distribution_4 * lv_4 * (iv_distribution == 4) +
    l_lv5 * lv_5 +
    l_lv5_x_iv_distribution_2 * lv_5 * (iv_distribution == 2) +
    l_lv5_x_iv_distribution_3 * lv_5 * (iv_distribution == 3) +
    l_lv5_x_iv_distribution_4 * lv_5 * (iv_distribution == 4) +
    l_eng * lv_e +
    l_eng_x_iv_distribution_2 * lv_e * (iv_distribution == 2) +
    l_eng_x_iv_distribution_3 * lv_e * (iv_distribution == 3) +
    l_eng_x_iv_distribution_4 * lv_e * (iv_distribution == 4)

  mnl_settings <- list(
    alternatives = c(attrition = 1, retention = 2),
    avail = 1,
    choiceVar = dv_retention,
    utilities = V
  )

  P[["choice"]] <- apollo_mnl(mnl_settings, functionality)
  P <- apollo_combineModels(P, apollo_inputs, functionality)
  P <- apollo_avgInterDraws(P, apollo_inputs, functionality)
  P <- apollo_prepareProb(P, apollo_inputs, functionality)

  return(P)
}

model <- apollo_estimate(
  apollo_beta,
  apollo_fixed,
  apollo_probabilities,
  apollo_inputs,
  estimate_settings = list(
    maxIterations = 1000,
    maxFunctionEvals = 100000,
    printLevel = 2
  )
)

apollo_saveOutput(model)
apollo_sink()
