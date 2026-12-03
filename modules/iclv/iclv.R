output_dir <- "dist/iclv_formative/202612011508"
model_name <- "iclv_formative_20261201"
# Starting values for the unrestricted run: an earlier run with the same
# parameters (its folder and model name), or NULL for the values in apollo_beta.
start_from <- "dist/iclv_formative/202612011508/iclv_formative_20261201"
if (!exists("restriction")) restriction <- NULL

if (exists("output_only") && output_only) {
  model <- apollo_loadModel(file.path(output_dir, model_name))
  output_model_results_to_xlsx(model, output_dir)
  return()
}

database <- read_sav("dist/data/database.sav") %>%
  filter(eligible_iclv == 1) %>%
  mutate(
    across(
      c(starts_with("att_")),
      ~ (.x - mean(.x, na.rm = TRUE)) / sd(.x, na.rm = TRUE)
    )
  ) %>%
  mutate(
    eng_survey_sentiment = eng_survey_sentiment /
      sd(eng_survey_sentiment, na.rm = TRUE)
  ) %>%
  mutate(
    eng_transport_mention = replace_na(eng_transport_mention, 1),
    eng_survey_sentiment = replace_na(eng_survey_sentiment, 0),
    # eng_reparticipation = replace_na(eng_reparticipation, 1),
    # eng_altruistic = replace_na(eng_altruistic, 1)
  ) %>%
  zap_labels() %>%
  zap_formats()

apollo_initialise()

if (!dir.exists(output_dir)) {
  dir.create(output_dir, recursive = TRUE)
}

apollo_control <- list(
  modelName = model_name,
  modelDescr = "",
  indivID = "meta_response_id",
  outputDirectory = output_dir,
  nCores = 4,
  analyticGrad = FALSE
)

if (is.null(restriction)) {
  pca_result_att <- run_pca(
    database %>%
      select(
        meta_response_id,
        starts_with("att_")
      ),
    target_dim = CONFIG$ICLV_SPECS_HARD$pca$attitudinal$dim,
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
      "RC5"
    ),
    model_specs = CONFIG$ICLV_SPECS_HARD
  )
}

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
  b_iv_working_or_studying_2 = 0,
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

  # # LV x work/student interactions -> utility
  # l_lv1_x_iv_working_or_studying_2 = 0,
  # l_lv2_x_iv_working_or_studying_2 = 0,
  # l_lv3_x_iv_working_or_studying_2 = 0,
  # l_lv4_x_iv_working_or_studying_2 = 0,
  # l_lv5_x_iv_working_or_studying_2 = 0,
  # l_eng_x_iv_working_or_studying_2 = 0,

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

  # Structural equation: terms selected by p < 1e-4 on the eligible_iclv sample
  # (run in output_dir); iv_distribution is kept in every equation by design
  a_a1_iv_age_1 = 0,
  a_a1_iv_age_3 = 0,
  a_a1_iv_bike_days_2 = 0,
  a_a1_iv_children_2 = 0,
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
  a_a2_iv_age_1 = 0,
  a_a2_iv_age_3 = 0,
  a_a2_iv_bike_days_2 = 0,
  a_a2_iv_children_2 = 0,
  a_a2_iv_distribution_2 = 0,
  a_a2_iv_distribution_3 = 0,
  a_a2_iv_distribution_4 = 0,
  a_a2_iv_gender_2 = 0,
  a_a2_iv_income = 0,
  a_a2_iv_online_shopping_grocery_2 = 0,
  a_a2_iv_online_shopping_grocery_3 = 0,
  a_a2_iv_ridehailing_2 = 0,
  a_a2_iv_ridehailing_3 = 0,
  a_a3_iv_age_1 = 0,
  a_a3_iv_age_3 = 0,
  a_a3_iv_bike_days_2 = 0,
  a_a3_iv_distribution_2 = 0,
  a_a3_iv_distribution_3 = 0,
  a_a3_iv_distribution_4 = 0,
  a_a3_iv_online_shopping_grocery_2 = 0,
  a_a3_iv_online_shopping_grocery_3 = 0,
  a_a3_iv_walk_days_2 = 0,
  # a_a4_iv_commute_frequency = 0,
  # a_a4_iv_income = 0,
  a_a4_iv_leisure_bus_1 = 0,
  a_a4_iv_leisure_bus_3 = 0,
  a_a4_iv_neighborhood_2 = 0,
  a_a4_iv_neighborhood_3 = 0,
  a_a4_iv_distribution_2 = 0,
  a_a4_iv_distribution_3 = 0,
  a_a4_iv_distribution_4 = 0,
  a_a4_iv_remote_work_frequency = 0,
  a_a4_iv_working_or_studying_2 = 0,
  a_a5_iv_bike_days_2 = 0,
  a_a5_iv_distribution_2 = 0,
  a_a5_iv_distribution_3 = 0,
  a_a5_iv_distribution_4 = 0,
  a_a5_iv_gender_2 = 0,
  a_a5_iv_income = 0,
  a_a5_iv_neighborhood_2 = 0,
  a_a5_iv_neighborhood_3 = 0,
  a_a5_iv_online_shopping_non_grocery_2 = 0,
  a_a5_iv_online_shopping_non_grocery_3 = 0,
  a_a5_iv_ridehailing_2 = 0,
  a_a5_iv_ridehailing_3 = 0,
  a_a5_iv_walk_days_2 = 0,

  # Measurement equation (attitudes)
  d_att_01_2 = 0,
  d_att_02_4 = 0,
  d_att_03_3 = 0,
  d_att_04_1 = 0,
  d_att_05_3 = 1, # Starts with 1 to avoid sign switching (LV3)
  d_att_06_1 = 0,
  d_att_07_1 = 0,
  d_att_08_3 = 0,
  d_att_09_5 = 1, # Starts with 1 to avoid sign switching (LV5)
  d_att_11_1 = 0,
  d_att_12_3 = 0,
  d_att_13_2 = 0,
  # d_att_14_5 = 0,
  d_att_15_4 = 0,
  d_att_16_5 = 0,
  d_att_17_4 = 1, # Starts with 1 to avoid sign switching (LV4)
  d_att_18_1 = 0,
  d_att_19_2 = 1, # Starts with 1 to avoid sign switching (LV2)
  d_att_20_5 = 0,
  # d_att_21_5 = 0,
  d_att_21_1 = 0,
  d_att_22_5 = 0,
  d_att_24_2 = 0,
  d_att_25_2 = 0,
  d_att_26_2 = 0,
  d_att_27_1 = 1, # Starts with 1 to avoid sign switching (LV1)
  d_att_28_1 = 0,
  d_att_29_5 = 0,
  d_att_30_3 = 0,
  s_att_01_2 = 1,
  s_att_02_4 = 1,
  s_att_03_3 = 1,
  s_att_04_1 = 1,
  s_att_05_3 = 1,
  s_att_06_1 = 1,
  s_att_07_1 = 1,
  s_att_08_3 = 1,
  s_att_09_5 = 1,
  s_att_11_1 = 1,
  s_att_12_3 = 1,
  s_att_13_2 = 1,
  # s_att_14_5 = 1,
  s_att_15_4 = 1,
  s_att_16_5 = 1,
  s_att_17_4 = 1,
  s_att_18_1 = 1,
  s_att_19_2 = 1,
  s_att_20_5 = 1,
  # s_att_21_5 = 1,
  s_att_21_1 = 1,
  s_att_22_5 = 1,
  s_att_24_2 = 1,
  s_att_25_2 = 1,
  s_att_26_2 = 1,
  s_att_27_1 = 1,
  s_att_28_1 = 1,
  s_att_29_5 = 1,
  s_att_30_3 = 1,

  # Measurement equation (engagement)
  d_eng_comment = 0,
  c_eng_comment = 1,
  d_eng_speeder_score = 0,
  c_eng_speeder_score = 1,
  d_eng_transport_mention = 0,
  c_eng_transport_mention = 1,
  d_eng_sentiment = 0,
  s_eng_sentiment = 1,
  m_eng_sentiment = 0,
  d_eng_c_matrix_low_variance = 0,
  c_eng_c_matrix_low_variance = 1,
  d_eng_late_trap = -1, # Starts with -1 to avoid sign switching (LVE)
  c_eng_late_trap = 1,
  c = 0
) %>%
  head(-1)

apollo_fixed <- c()

# The sign of the engagement factor is not identified, so starting from an
# earlier run also keeps that run's orientation (d_eng_late_trap < 0 in
# 202612011508). R1/R2 start from the unrestricted run instead (2026-12-03).
if (is.null(restriction) && !is.null(start_from)) {
  start_beta <- apollo_loadModel(start_from)$estimate
  stopifnot(setequal(names(start_beta), names(apollo_beta)))
  apollo_beta <- start_beta[names(apollo_beta)]
}

# ---------------------------------------------------------------------------
# Draws for LVs (one per LV)
# ---------------------------------------------------------------------------
apollo_draws <- list(
  interDrawsType = "mlhs",
  interNDraws = 1000,
  interUnifDraws = c(),
  interNormDraws = c(
    "n_1",
    "n_2",
    "n_3",
    "n_4",
    "n_5",
    "n_e"
  ),
  intraDrawsType = "",
  intraNDraws = 0,
  intraUnifDraws = c(),
  intraNormDraws = c()
)

# ---------------------------------------------------------------------------
# LV structural equations <97> formative: travel behaviors -> LV
# n_k is the structural residual (unexplained variance in LV)
# ---------------------------------------------------------------------------
apollo_randCoeff <- function(apollo_beta, apollo_inputs) {
  randcoeff <- list()

  randcoeff[["lv_1"]] <- n_1 +
    a_a1_iv_age_1 * (iv_age == 1) +
    a_a1_iv_age_3 * (iv_age == 3) +
    a_a1_iv_bike_days_2 * (iv_bike_days == 2) +
    a_a1_iv_children_2 * (iv_children == 2) +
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
    a_a1_iv_online_shopping_grocery_3 * (iv_online_shopping_grocery == 3) +
    0

  randcoeff[["lv_2"]] <- n_2 +
    a_a2_iv_age_1 * (iv_age == 1) +
    a_a2_iv_age_3 * (iv_age == 3) +
    a_a2_iv_bike_days_2 * (iv_bike_days == 2) +
    a_a2_iv_children_2 * (iv_children == 2) +
    a_a2_iv_distribution_2 * (iv_distribution == 2) +
    a_a2_iv_distribution_3 * (iv_distribution == 3) +
    a_a2_iv_distribution_4 * (iv_distribution == 4) +
    a_a2_iv_gender_2 * (iv_gender == 2) +
    a_a2_iv_income * iv_income +
    a_a2_iv_online_shopping_grocery_2 * (iv_online_shopping_grocery == 2) +
    a_a2_iv_online_shopping_grocery_3 * (iv_online_shopping_grocery == 3) +
    a_a2_iv_ridehailing_2 * (iv_ridehailing == 2) +
    a_a2_iv_ridehailing_3 * (iv_ridehailing == 3) +
    0

  randcoeff[["lv_3"]] <- n_3 +
    a_a3_iv_age_1 * (iv_age == 1) +
    a_a3_iv_age_3 * (iv_age == 3) +
    a_a3_iv_bike_days_2 * (iv_bike_days == 2) +
    a_a3_iv_distribution_2 * (iv_distribution == 2) +
    a_a3_iv_distribution_3 * (iv_distribution == 3) +
    a_a3_iv_distribution_4 * (iv_distribution == 4) +
    a_a3_iv_online_shopping_grocery_2 * (iv_online_shopping_grocery == 2) +
    a_a3_iv_online_shopping_grocery_3 * (iv_online_shopping_grocery == 3) +
    a_a3_iv_walk_days_2 * (iv_walk_days == 2) +
    0

  randcoeff[["lv_4"]] <- n_4 +
    # a_a4_iv_commute_frequency * iv_commute_frequency +
    # a_a4_iv_income * iv_income +
    a_a4_iv_leisure_bus_1 * (iv_leisure_bus == 1) +
    a_a4_iv_leisure_bus_3 * (iv_leisure_bus == 3) +
    a_a4_iv_neighborhood_2 * (iv_neighborhood == 2) +
    a_a4_iv_neighborhood_3 * (iv_neighborhood == 3) +
    a_a4_iv_distribution_2 * (iv_distribution == 2) +
    a_a4_iv_distribution_3 * (iv_distribution == 3) +
    a_a4_iv_distribution_4 * (iv_distribution == 4) +
    a_a4_iv_remote_work_frequency * iv_remote_work_frequency +
    a_a4_iv_working_or_studying_2 * (iv_working_or_studying == 2) +
    0

  randcoeff[["lv_5"]] <- n_5 +
    a_a5_iv_bike_days_2 * (iv_bike_days == 2) +
    a_a5_iv_distribution_2 * (iv_distribution == 2) +
    a_a5_iv_distribution_3 * (iv_distribution == 3) +
    a_a5_iv_distribution_4 * (iv_distribution == 4) +
    a_a5_iv_gender_2 * (iv_gender == 2) +
    a_a5_iv_income * iv_income +
    a_a5_iv_neighborhood_2 * (iv_neighborhood == 2) +
    a_a5_iv_neighborhood_3 * (iv_neighborhood == 3) +
    a_a5_iv_online_shopping_non_grocery_2 * (iv_online_shopping_non_grocery == 2) +
    a_a5_iv_online_shopping_non_grocery_3 * (iv_online_shopping_non_grocery == 3) +
    a_a5_iv_ridehailing_2 * (iv_ridehailing == 2) +
    a_a5_iv_ridehailing_3 * (iv_ridehailing == 3) +
    a_a5_iv_walk_days_2 * (iv_walk_days == 2) +
    0

  randcoeff[["lv_e"]] <- n_e

  return(randcoeff)
}

apollo_inputs <- apollo_validateInputs()

# ---------------------------------------------------------------------------
# Probabilities
# ---------------------------------------------------------------------------
apollo_probabilities <- function(
    apollo_beta,
    apollo_inputs,
    functionality = "estimate") {
  apollo_attach(apollo_beta, apollo_inputs)
  on.exit(apollo_detach(apollo_beta, apollo_inputs))

  P <- list()

  # Indicator assignment from the PCA on the eligible_iclv sample (run in output_dir)
  attitude_indicators <- list(
    `1` = c("att_04", "att_06", "att_07", "att_11", "att_18", "att_21", "att_27", "att_28"),
    `2` = c("att_01", "att_13", "att_19", "att_24", "att_25", "att_26"),
    `3` = c("att_03", "att_05", "att_08", "att_12", "att_30"),
    `4` = c("att_02", "att_15", "att_17"),
    `5` = c(
      "att_09",
      # "att_14", # every |loading| < 0.3 in that PCA
      "att_16",
      "att_20",
      # "att_21", # moved to LV1
      "att_22",
      "att_29"
    )
  )
  for (component in names(attitude_indicators)) {
    for (indicator in attitude_indicators[[component]]) {
      P[[indicator]] <- apollo_normalDensity(
        list(
          outcomeNormal = get(indicator),
          xNormal = get(paste0("d_", indicator, "_", component)) *
            get(paste0("lv_", component)),
          mu = 0,
          sigma = get(paste0("s_", indicator, "_", component))
        ),
        functionality
      )
    }
  }

  P[["eng_comment"]] <- apollo_mnl(
    list(
      alternatives = c(not_commented = 1, commented = 2),
      avail = 1,
      choiceVar = eng_comment,
      utilities = list(
        not_commented = 0,
        commented = c_eng_comment + d_eng_comment * lv_e
      )
    ),
    functionality
  )
  P[["eng_speeder_score"]] <- apollo_mnl(
    list(
      alternatives = c(not_speeder = 1, speeder = 2),
      avail = 1,
      choiceVar = eng_speeder_score,
      utilities = list(
        not_speeder = 0,
        speeder = c_eng_speeder_score + d_eng_speeder_score * lv_e
      )
    ),
    functionality
  )
  P[["eng_c_matrix_low_variance"]] <- apollo_mnl(
    list(
      alternatives = c(no = 1, yes = 2),
      avail = 1,
      choiceVar = eng_c_matrix_low_variance,
      utilities = list(
        no = 0,
        yes = c_eng_c_matrix_low_variance + d_eng_c_matrix_low_variance * lv_e
      )
    ),
    functionality
  )
  P[["eng_late_trap"]] <- apollo_mnl(
    list(
      alternatives = c(no = 1, yes = 2),
      avail = 1,
      choiceVar = eng_late_trap,
      utilities = list(
        no = 0,
        yes = c_eng_late_trap + d_eng_late_trap * lv_e
      )
    ),
    functionality
  )
  P[["eng_transport_mention"]] <- apollo_mnl(
    list(
      alternatives = c(not_mentioned = 1, mentioned = 2),
      avail = list(not_mentioned = 1, mentioned = eng_comment == 2),
      choiceVar = eng_transport_mention,
      utilities = list(
        not_mentioned = 0,
        mentioned = c_eng_transport_mention + d_eng_transport_mention * lv_e
      )
    ),
    functionality
  )
  P[["eng_sentiment"]] <- apollo_normalDensity(
    list(
      outcomeNormal = eng_survey_sentiment,
      xNormal = d_eng_sentiment * lv_e,
      mu = m_eng_sentiment,
      sigma = s_eng_sentiment
    ),
    functionality
  ) * (eng_comment == 2) + (eng_comment == 1)

  # Choice model (ICLV: attrition vs. retention)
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
    b_iv_working_or_studying_2 * (iv_working_or_studying == 2) +
    b_iv_distribution_2 * (iv_distribution == 2) +
    b_iv_distribution_3 * (iv_distribution == 3) +
    b_iv_distribution_4 * (iv_distribution == 4) +
    l_lv1 * lv_1 +
    # l_lv1_x_iv_working_or_studying_2 * lv_1 * (iv_working_or_studying == 2) +
    l_lv1_x_iv_distribution_2 * lv_1 * (iv_distribution == 2) +
    l_lv1_x_iv_distribution_3 * lv_1 * (iv_distribution == 3) +
    l_lv1_x_iv_distribution_4 * lv_1 * (iv_distribution == 4) +
    l_lv2 * lv_2 +
    # l_lv2_x_iv_working_or_studying_2 * lv_2 * (iv_working_or_studying == 2) +
    l_lv2_x_iv_distribution_2 * lv_2 * (iv_distribution == 2) +
    l_lv2_x_iv_distribution_3 * lv_2 * (iv_distribution == 3) +
    l_lv2_x_iv_distribution_4 * lv_2 * (iv_distribution == 4) +
    l_lv3 * lv_3 +
    # l_lv3_x_iv_working_or_studying_2 * lv_3 * (iv_working_or_studying == 2) +
    l_lv3_x_iv_distribution_2 * lv_3 * (iv_distribution == 2) +
    l_lv3_x_iv_distribution_3 * lv_3 * (iv_distribution == 3) +
    l_lv3_x_iv_distribution_4 * lv_3 * (iv_distribution == 4) +
    l_lv4 * lv_4 +
    # l_lv4_x_iv_working_or_studying_2 * lv_4 * (iv_working_or_studying == 2) +
    l_lv4_x_iv_distribution_2 * lv_4 * (iv_distribution == 2) +
    l_lv4_x_iv_distribution_3 * lv_4 * (iv_distribution == 3) +
    l_lv4_x_iv_distribution_4 * lv_4 * (iv_distribution == 4) +
    l_lv5 * lv_5 +
    # l_lv5_x_iv_working_or_studying_2 * lv_5 * (iv_working_or_studying == 2) +
    l_lv5_x_iv_distribution_2 * lv_5 * (iv_distribution == 2) +
    l_lv5_x_iv_distribution_3 * lv_5 * (iv_distribution == 3) +
    l_lv5_x_iv_distribution_4 * lv_5 * (iv_distribution == 4) +
    l_eng * lv_e +
    # l_eng_x_iv_working_or_studying_2 * lv_e * (iv_working_or_studying == 2) +
    l_eng_x_iv_distribution_2 * lv_e * (iv_distribution == 2) +
    l_eng_x_iv_distribution_3 * lv_e * (iv_distribution == 3) +
    l_eng_x_iv_distribution_4 * lv_e * (iv_distribution == 4) +
    0

  mnl_settings <- list(
    alternatives = c(attrition = 0, retention = 1),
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

# ---- ARCHIVE_EXCLUDE_START ----
local({
  src <- file.path("modules", "iclv", "iclv.R")
  lines <- readLines(src, encoding = "UTF-8")
  s <- which(lines == "# ---- ARCHIVE_EXCLUDE_START ----")
  e <- which(lines == "# ---- ARCHIVE_EXCLUDE_END ----")
  writeLines(
    lines[c(seq_len(s - 1), seq(e + 1, length(lines)))],
    file.path(output_dir, "iclv.R")
  )
})

write_json(
  CONFIG$ICLV_SPECS_HARD,
  file.path(output_dir, "model_specs.json")
)

write_json(
  CONFIG$VARIABLES,
  file.path(output_dir, "variables.json")
)
# ---- ARCHIVE_EXCLUDE_END ----

if (is.null(restriction)) {
  model <- apollo_estimate(
    apollo_beta,
    apollo_fixed,
    apollo_probabilities,
    apollo_inputs,
    estimate_settings = list(
      maxIterations = 1000,
      printLevel = 2,
      hessianRoutine = "none"
    )
  )

  # Covariance without parameter scaling: the measurement block builds d_/s_
  # names with get(), which Apollo's scaling cannot rewrite, and Apollo 0.3.9
  # then evaluates the Hessian at the wrong point (2026-11-30).
  L <- apollo_varcov(
    apollo_beta = model$estimate,
    apollo_fixed = model$apollo_fixed,
    varcov_settings = list(
      apollo_probabilities = apollo_probabilities,
      apollo_inputs = apollo_inputs,
      scaleBeta = FALSE
    )
  )
  for (i in names(L)) model[[i]] <- L[[i]]
  cat(sprintf(
    "Hessian: max eigenvalue %.4g, NaN se %d, NaN robse %d\n",
    max(L$hessianEigenValue), sum(is.nan(L$se)), sum(is.nan(L$robse))
  ))
  # Apollo 0.3.9 prints only the BHHH columns and matrices while
  # estimate_settings$hessianRoutine is "none", which also leaves
  # output_model_results_to_xlsx() without the Rob columns. Record the numDeriv
  # Hessian from apollo_varcov() so both show the classical and robust results
  # (2026-12-03).
  model$estimate_settings$hessianRoutine <- "numDeriv"

  apollo_saveOutput(model)
}

if (is.null(restriction)) {
  output_model_results_to_xlsx(model, output_dir)
} else {
  # -------------------------------------------------------------------------
  # Restricted runs
  #   R2: the 18 latent-variable x channel interactions fixed at zero
  #   R1: all 24 latent-variable utility terms fixed at zero
  # Starting values are the unrestricted solution; the data, the draw type, the
  # draw count and the seed are untouched, so the draws are common and the
  # log-likelihoods are differenceable against the unrestricted run.
  # -------------------------------------------------------------------------
  lv_names <- c("lv1", "lv2", "lv3", "lv4", "lv5", "eng")
  r2_terms <- paste0("l_", rep(lv_names, each = 3), "_x_iv_distribution_", 2:4)
  r1_terms <- c(paste0("l_", lv_names), r2_terms)
  restricted_terms <- switch(restriction,
    R1 = r1_terms,
    R2 = r2_terms,
    stop("restriction must be \"R1\" or \"R2\"")
  )

  unrestricted <- apollo_loadModel(file.path(output_dir, model_name))
  stopifnot(setequal(names(apollo_beta), names(unrestricted$estimate)))
  stopifnot(all(restricted_terms %in% names(apollo_beta)))

  apollo_beta <- unrestricted$estimate[names(apollo_beta)]
  apollo_beta[restricted_terms] <- 0
  apollo_fixed <- restricted_terms
  apollo_control$modelName <- paste0(model_name, "_", tolower(restriction))
  apollo_inputs <- apollo_validateInputs()

  # ---- gate 1: common draws ----
  llk <- function(b) {
    log(apollo_probabilities(b, apollo_inputs, functionality = "estimate"))
  }
  ll_i <- llk(unrestricted$estimate)
  stopifnot(length(ll_i) == nrow(database))
  cat(sprintf(
    "gate 1  LL at the unrestricted estimates: %.4f  (target %.4f)\n",
    sum(ll_i), unrestricted$maximum
  ))
  stopifnot(abs(sum(ll_i) - unrestricted$maximum) < 1e-2)

  model <- apollo_estimate(
    apollo_beta,
    apollo_fixed,
    apollo_probabilities,
    apollo_inputs,
    estimate_settings = list(
      maxIterations = 1000,
      printLevel = 2,
      hessianRoutine = "none"
    )
  )

  apollo_saveOutput(model)

  # ---- gates 2-4 and the report ----
  k_unr <- length(unrestricted$estimate) # apollo_fixed was empty in that run
  k_res <- length(apollo_beta) - length(apollo_fixed)
  lr <- 2 * (unrestricted$maximum - model$maximum)
  df <- k_unr - k_res
  anchors <- c(
    "d_att_27_1", "d_att_19_2", "d_att_05_3",
    "d_att_17_4", "d_att_09_5", "d_eng_late_trap"
  )

  cat(sprintf(
    "\n%s  LL = %.4f  k = %d  LR = %.3f on %d df  p = %.4f\n",
    restriction, model$maximum, k_res, lr, df,
    pchisq(lr, df, lower.tail = FALSE)
  ))
  cat(sprintf(
    "gate 2  monotone (LL_res <= LL_unr): %s\n",
    model$maximum <= unrestricted$maximum + 1e-6
  ))
  cat(sprintf(
    "gate 3  anchor signs unchanged: %s\n",
    all(sign(model$estimate[anchors]) == sign(unrestricted$estimate[anchors]))
  ))
  print(data.frame(
    unrestricted = unrestricted$estimate[anchors],
    restricted = model$estimate[anchors]
  ))
  cat(sprintf(
    "gate 4  restricted terms all zero: %s\n",
    all(model$estimate[restricted_terms] == 0)
  ))
}

apollo_sink()
