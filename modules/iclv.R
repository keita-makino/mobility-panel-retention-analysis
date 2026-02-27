iclv <- function(database) {
  model_name <- CONFIG$ICLV_SPECS$type
  timestamp <- format(Sys.time(), "%Y%m%d_%H%M")
  output_dir <- file.path("dist", model_name, "archive", timestamp)

  # Create output directory if it doesn't exist
  if (!dir.exists(output_dir)) {
    dir.create(output_dir, recursive = TRUE)
  }

  current_beta = get_current_beta()

  apollo_initialise()

  # Run diagnostic regressions (Structural Equation Part)
  structural_specs <- structural_regression(database)

  model_name <- "iclv"

  apollo_initialise()

  apollo_control <- list(
    modelName = model_name,
    modelDescr = "",
    indivID = "meta_response_id",
    outputDirectory = output_dir,
    nCores = 1,
    analyticGrad = FALSE
  )
  assign("apollo_control", apollo_control, envir = globalenv())

  equation_table_b <- generate_variable_equation_table(
    interaction_main = CONFIG$ICLV_SPECS$choice_interaction_main,
    interaction_prod = CONFIG$ICLV_SPECS$choice_interaction_prod
  )

  apollo_beta <- eval(
    parse(
      text = generate_apollo_beta(equation_table_b$id)
    )
  )

  # Add latent variable parameters
  lv_ids = paste0("lv", 1:CONFIG$ICLV_SPECS$n_factors)
  equation_table_l <- generate_variable_equation_table(
    append(
      CONFIG$VARIABLES$ivs %>%
        keep(~ .x$id %in% CONFIG$ICLV_SPECS$choice_interaction_prod),
      lapply(lv_ids, function(id) {
        list(
          id = id,
          variable = id,
          type = "numeric"
        )
      })
    ),
    interaction_main = lv_ids,
    interaction_prod = CONFIG$ICLV_SPECS$choice_interaction_prod
  )

  apollo_beta <- c(
    apollo_beta,
    eval(
      parse(
        text = equation_table_l$id %>%
          generate_apollo_beta(type = "l")
      )
    )
  )

  # Add structural model parameters
  equation_table_a = list()
  for (i in 1:CONFIG$ICLV_SPECS$n_factors) {
    equation_table_a[[i]] = generate_variable_equation_table(
      CONFIG$VARIABLES$ivs %>%
        keep(~ .x$id %in% structural_specs[[as.character(i)]]),
    )
    apollo_beta = c(
      apollo_beta,
      eval(
        parse(
          text = equation_table_a[[i]]$id %>%
            generate_apollo_beta(type = paste0("a", i))
        )
      )
    )
  }

  # Add measurement model parameters
  factor_indices <- get_max_factor_indices()
  m_ids = factor_indices %>%
    filter(!is.na(max_factor_index)) %>%
    transmute(
      s = paste0(row_index, "_", max_factor_index),
    ) %>%
    pull(s)

  apollo_beta = c(
    apollo_beta,
    generate_apollo_beta(m_ids, type = "d") %>% parse(text = .) %>% eval(),
    generate_apollo_beta(m_ids, type = "s", value = 1) %>%
      parse(text = .) %>%
      eval()
  )

  # Remove duplicates by name (keep first occurrence)
  apollo_beta <- apollo_beta[!duplicated(names(apollo_beta))]

  if (nrow(current_beta) > 0) {
    # Overwrite the value of apollo beta with the current value if the column exists in the iterations CSV
    apollo_beta = apollo_beta %>%
      # Convert to tibble for easier manipulation, using the column names
      enframe(name = "term", value = "value_default") %>%
      left_join(
        current_beta %>%
          pivot_longer(
            cols = everything(),
            names_to = "term",
            values_to = "value_estimated"
          ),
        by = "term"
      ) %>%
      mutate(
        value = if_else(
          !is.na(value_estimated),
          value_estimated,
          value_default
        )
      ) %>%
      select(term, value) %>%
      # Convert back to named vector, using the term as names and value as values
      deframe() %>%
      # Convert NA to 0 (for terms that are in apollo_beta but not in current_beta)
      replace_na(0)
  }

  assign("apollo_beta", apollo_beta, envir = globalenv())

  apollo_fixed <- c()
  assign("apollo_fixed", apollo_fixed, envir = globalenv())

  apollo_draws <- list(
    interDrawsType = "mlhs",
    interNDraws = 100,
    interUnifDraws = c(),
    interNormDraws = paste0("n_", 1:CONFIG$ICLV_SPECS$n_factors),
    intraDrawsType = "",
    intraNDraws = 0,
    intraUnifDraws = c(),
    intraNormDraws = c()
  )

  apollo_randCoeff <- function(apollo_beta, apollo_inputs) {
    randcoeff <- list()

    for (i in 1:CONFIG$ICLV_SPECS$n_factors) {
      # Generate the expression for a structural equation of the form:
      randcoeff[[paste0("lv", i)]] <- eval(
        generate_v_expr(
          equation_table_a[[i]] %>%
            mutate(id = paste0("a", i, "_", id)),
          asc = paste0("n_", i)
        )
      )
    }

    randcoeff

    return(randcoeff)
  }
  assign("apollo_randCoeff", apollo_randCoeff, envir = globalenv())

  apollo_inputs <- apollo_validateInputs()

  apollo_probabilities <-
    function(apollo_beta, apollo_inputs, functionality = "estimate") {
      apollo_attach(apollo_beta, apollo_inputs)
      on.exit(apollo_detach(apollo_beta, apollo_inputs))

      P <- list()

      for (r in factor_indices$row_index) {
        row = factor_indices %>% filter(row_index == r)
        row_index <- row$row_index[[1]]
        factor_index <- row$max_factor_index[[1]]

        if (is.na(factor_index)) {
          next
        }

        att_id <- paste0("att_", row_index)

        meas_settings <- list(
          outcomeNormal = get(att_id),
          xNormal = get(paste0("d_", row_index, "_", factor_index)) *
            get(paste0("lv", factor_index)),
          mu = 0,
          sigma = get(paste0("s_", row_index, "_", factor_index))
        )

        assign(
          paste0("normalDensity_settings_", row_index, "_", factor_index),
          meas_settings,
          envir = environment()
        )

        P[[att_id]] <- apollo_normalDensity(meas_settings, functionality)
      }

      # Choice Model Utilities
      V <- list()
      V[["attrition"]] <- 0

      V[["retention"]] <- eval(
        generate_v_expr(
          bind_rows(
            equation_table_b %>%
              mutate(id = paste0("b_", id)),
            equation_table_l %>%
              mutate(id = paste0("l_", id))
          )
        )
      )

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
    estimate_settings = list(maxIterations = 1000, printLevel = 2)
  )

  apollo_saveOutput(model)
  apollo_sink()

  output_text <- capture.output(
    model %>%
      apollo_modelOutput(modelOutput_settings = list(printPVal = 2))
  )

  rows <- c(grep("Estimates:", output_text), length(output_text))
  estimates_text <- output_text[(rows[1] + 1):(rows[2] - 1)] %>%
    str_replace_all("\\s+", "\t")

  model_results_df <- estimates_text %>%
    paste(collapse = "\n") %>%
    read.delim(text = ., sep = "\t", stringsAsFactors = FALSE) %>%
    as_tibble()

  colnames(model_results_df) <- c(
    "term",
    "estimate",
    "std_error",
    "t_statistic",
    "p_value",
    "rob_std_error",
    "rob_t_statistic",
    "rob_p_value"
  )

  model_results_df <- model_results_df %>%
    mutate(
      across(
        c(
          estimate,
          std_error,
          t_statistic,
          p_value,
          rob_std_error,
          rob_t_statistic,
          rob_p_value
        ),
        ~ as.numeric(.)
      )
    )

  write.table(
    model_results_df,
    file.path(output_dir, paste0(model_name, "_coefs.csv")),
    sep = ",",
    row.names = FALSE,
    col.names = TRUE
  )

  # Write metadata used for the model estimation to a JSON file for future reference
  list(
    date = timestamp,
    model_name = model_name,
    CONFIG = CONFIG %>%
      keep(names(.) %in% c("VARIABLES", "ICLV_SPECS"))
  ) %>%
    jsonlite::write_json(
      file.path(output_dir, paste0(model_name, "_specs.json")),
      pretty = TRUE,
      auto_unbox = TRUE
    )
}
