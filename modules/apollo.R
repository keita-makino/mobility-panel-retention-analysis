apollo = function(database, output_only = FALSE, use_latest_folder = FALSE) {
  model_name <- CONFIG$ICLV_SPECS$type
  if (use_latest_folder) {
    # Find the latest folder in dist/model_name/archive
    archive_dir <- file.path("dist", model_name, "archive")
    folders <- list.dirs(archive_dir, full.names = TRUE, recursive = FALSE)
    latest_folder <- folders[which.max(file.info(folders)$ctime)]
    output_dir <- latest_folder
  } else {
    timestamp <- format(Sys.time(), "%Y%m%d_%H%M")
    output_dir <- file.path("dist", model_name, "archive", timestamp)
  }

  # Create output directory if it doesn't exist
  if (!dir.exists(output_dir)) {
    dir.create(output_dir, recursive = TRUE)
  }

  if (!output_only) {
    model = apollo_model_run(database, model_name, output_dir)

    list(
      date = timestamp,
      model_name = model_name,
      n_obs = model$nObs,
      CONFIG = CONFIG %>%
        keep(names(.) %in% c("VARIABLES", "ICLV_SPECS"))
    ) %>%
      jsonlite::write_json(
        file.path(output_dir, paste0(model_name, "_specs.json")),
        pretty = TRUE,
        auto_unbox = TRUE
      )
  } else {
    model <- apollo_loadModel(
      file.path(
        output_dir,
        model_name
      )
    )
  }

  output_coefs(model, output_dir)
}

apollo_model_run <- function(database, model_name, output_dir) {
  current_beta = get_current_beta(output_dir)

  apollo_initialise()

  apollo_control <- list(
    modelName = model_name,
    modelDescr = "",
    indivID = "meta_response_id",
    outputDirectory = output_dir,
    nCores = 1
  )
  assign("apollo_control", apollo_control, envir = globalenv())

  variables = CONFIG$ICLV_SPECS$variables
  assign("variables", variables, envir = globalenv())

  ivs_name <- get_variable_names_by_roles(c("fixed_ivs"))
  indicators_name <- get_variable_names_by_roles(c("fixed_indicators"))

  if (CONFIG$ICLV_SPECS$type %>% str_detect("iclv")) {
    # run factor analysis with the data
    pca_result = identify_measurement_model(database, output_dir)

    ivs_name = c(
      ivs_name,
      pca_result$index %>%
        filter(is.na(max_component_index)) %>%
        pull(variable)
    )
  }

  ivs_interaction_main_name = intersect(
    ivs_name,
    get_variable_names_by_roles(c("interaction_main"))
  )
  ivs_interaction_prod_name = intersect(
    ivs_name,
    get_variable_names_by_roles(c("interaction_prod"))
  )

  equation_table_b <- generate_variable_equation_table(
    ivs_name %>% get_variable_definitions_by_names(),
    interaction_main = ivs_interaction_main_name,
    interaction_prod = ivs_interaction_prod_name
  )
  assign("equation_table_b", equation_table_b, envir = globalenv())

  apollo_beta <- eval(
    parse(
      text = generate_apollo_beta(equation_table_b$id)
    )
  )

  if (CONFIG$ICLV_SPECS$type %>% str_detect("iclv")) {
    # Add latent variable parameters
    lv_ids = paste0("lv", 1:CONFIG$ICLV_SPECS$factor_analysis$nfactors)
    ivs_interaction_prod = get_variable_definitions_by_names(
      ivs_interaction_prod_name
    )
    equation_table_l <- generate_variable_equation_table(
      append(
        lv_ids %>% map(~ list(id = .x, variable = .x, type = "numeric")),
        ivs_interaction_prod
      ),
      interaction_main = lv_ids,
      interaction_prod = ivs_interaction_prod_name,
      is_prod_included = FALSE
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

    assign("equation_table_l", equation_table_l, envir = globalenv())
  }

  equation_table_a = list()
  # Add structural model parameters
  if (CONFIG$ICLV_SPECS$type %>% str_detect("iclv_full")) {
    # Run diagnostic regressions (Structural Equation Part)
    structural_specs <- structural_regression(database, output_dir, pca_result)

    for (i in 1:CONFIG$ICLV_SPECS$factor_analysis$nfactors) {
      equation_table_a[[i]] = generate_variable_equation_table(
        structural_specs[[as.character(i)]] %>%
          get_variable_definitions_by_names(),
      )

      assign("equation_table_a", equation_table_a, envir = globalenv())

      apollo_beta = c(
        apollo_beta,
        eval(
          parse(
            text = equation_table_a[[i]]$id %>%
              generate_apollo_beta(type = paste0("a_", "a", i))
          )
        )
      )
    }
  }

  # Add measurement model parameters
  if (CONFIG$ICLV_SPECS$type %>% str_detect("iclv")) {
    m_ids = pca_result$index %>%
      filter(!is.na(max_component_index)) %>%
      transmute(
        s = paste0(variable, "_", max_component_index),
      ) %>%
      pull(s)

    apollo_beta = c(
      apollo_beta,
      generate_apollo_beta(m_ids, type = "d") %>% parse(text = .) %>% eval(),
      generate_apollo_beta(m_ids, type = "s", value = 1) %>%
        parse(text = .) %>%
        eval()
    )
  }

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
      deframe()
  }

  assign("apollo_beta", apollo_beta, envir = globalenv())

  apollo_fixed <- c()
  assign("apollo_fixed", apollo_fixed, envir = globalenv())

  if (CONFIG$ICLV_SPECS$type %>% str_detect("iclv")) {
    apollo_draws <- list(
      interDrawsType = "mlhs",
      interNDraws = 100,
      interUnifDraws = c(),
      interNormDraws = paste0(
        "n",
        1:CONFIG$ICLV_SPECS$factor_analysis$nfactors
      ),
      intraDrawsType = "",
      intraNDraws = 0,
      intraUnifDraws = c(),
      intraNormDraws = c()
    )
    assign("apollo_draws", apollo_draws, envir = globalenv())
  }

  if (CONFIG$ICLV_SPECS$type %>% str_detect("iclv")) {
    apollo_randCoeff <- function(apollo_beta, apollo_inputs) {
      randcoeff <- list()

      for (i in 1:CONFIG$ICLV_SPECS$factor_analysis$nfactors) {
        # Generate the expression for a structural equation of the form:
        if (CONFIG$ICLV_SPECS$type %>% str_detect("iclv_full")) {
          randcoeff[[paste0("lv", i)]] <- eval(
            generate_v_expr(
              equation_table_a[[i]] %>%
                mutate(id = paste0("a_", "a", i, "_", id)),
              asc = paste0("n", i)
            )
          )
        } else {
          randcoeff[[paste0("lv", i)]] <- eval(
            parse(text = paste0("n", i))
          )
        }
      }

      randcoeff

      return(randcoeff)
    }
    assign("apollo_randCoeff", apollo_randCoeff, envir = globalenv())
  }

  database <- database %>% haven::zap_labels() %>% haven::zap_formats()

  apollo_inputs <- apollo_validateInputs()
  assign("apollo_inputs", apollo_inputs, envir = globalenv())

  apollo_probabilities <-
    function(apollo_beta, apollo_inputs, functionality = "estimate") {
      apollo_attach(apollo_beta, apollo_inputs)
      on.exit(apollo_detach(apollo_beta, apollo_inputs))

      P <- list()

      if (CONFIG$ICLV_SPECS$type %>% str_detect("iclv")) {
        for (i in seq_len(nrow(pca_result$index))) {
          variable <- pca_result$index$variable[i]
          max_component_index <- pca_result$index$max_component_index[i]

          if (is.na(max_component_index)) {
            next
          }

          meas_settings <- list(
            componentName = paste0("meas_", variable, "_", max_component_index),
            outcomeNormal = get(variable),
            xNormal = get(paste0("d_", variable, "_", max_component_index)) *
              get(paste0("lv", max_component_index)),
            mu = 0,
            sigma = get(paste0("s_", variable, "_", max_component_index))
          )

          P[[variable]] <- apollo_normalDensity(meas_settings, functionality)
        }
      }

      # Choice Model Utilities
      V <- list()
      V[["attrition"]] <- 0

      if (CONFIG$ICLV_SPECS$type %>% str_detect("iclv")) {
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
      } else {
        V[["retention"]] <- eval(
          generate_v_expr(
            equation_table_b %>%
              mutate(id = paste0("b_", id))
          )
        )
      }

      mnl_settings <- list(
        alternatives = c(attrition = 1, retention = 2),
        avail = 1,
        choiceVar = dv_retention,
        utilities = V
      )

      if (CONFIG$ICLV_SPECS$type %>% str_detect("iclv")) {
        P[["choice"]] <- apollo_mnl(mnl_settings, functionality)
        P <- apollo_combineModels(P, apollo_inputs, functionality)
        P <- apollo_avgInterDraws(P, apollo_inputs, functionality)
      } else {
        P[["model"]] <- apollo_mnl(mnl_settings, functionality)
      }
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

  return(model)
}
