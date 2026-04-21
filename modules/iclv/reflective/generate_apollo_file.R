generate_apollo_file_reflective = function(database, model_name, output_dir) {
  current_beta = get_current_beta(output_dir)

  ivs_name <- get_variable_names_by_roles(c("fixed_ivs"))
  indicators_name <- get_variable_names_by_roles(c("fixed_indicators"))

  database = database %>%
    haven::zap_labels() %>%
    haven::zap_formats()

  if (CONFIG$ICLV_SPECS$type %>% str_detect("iclv")) {
    # run pca with the data
    pca_result = identify_measurement_model(database, output_dir)

    ordinal_var_names = pca_result$index %>%
      filter(!is.na(max_component_index)) %>%
      pull(variable) %>%
      get_variable_definitions_by_names() %>%
      keep(~ .$type == "ordinal") %>%
      map_chr(~ .$id)

    scaling_var_names = pca_result$index %>%
      filter(!is.na(max_component_index)) %>%
      pull(variable) %>%
      setdiff(ordinal_var_names)

    database = database %>%
      mutate(across(all_of(scaling_var_names), ~ scale(.x) %>% as.vector()))

    ivs_name = c(
      ivs_name,
      pca_result$index %>%
        filter(is.na(max_component_index)) %>%
        pull(variable)
    )
  }

  assign("database", database, envir = globalenv())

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

  apollo_beta <- eval(
    parse(
      text = generate_apollo_beta(equation_table_b$id, type = "b", asc = "asc")
    )
  )

  if (CONFIG$ICLV_SPECS$type %>% str_detect("iclv")) {
    # Add latent variable parameters
    l_ids = paste0("lv", 1:CONFIG$ICLV_SPECS$pca$dim)

    equation_table_l <- generate_variable_equation_table(
      append(
        l_ids %>%
          map(~ list(id = .x, variable = .x, type = "numeric")),
        get_variable_definitions_by_names(
          ivs_interaction_prod_name
        )
      ),
      interaction_main = l_ids,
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
  }

  equation_table_a = list()
  # Add structural model parameters
  if (CONFIG$ICLV_SPECS$type %>% str_detect("iclv_full")) {
    # Run diagnostic regressions (Structural Equation Part)
    structural_specs <- structural_regression(database, output_dir, pca_result)

    for (i in 1:CONFIG$ICLV_SPECS$pca$dim) {
      equation_table_a[[i]] = generate_variable_equation_table(
        structural_specs[[as.character(i)]] %>%
          get_variable_definitions_by_names(),
      )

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
    ordinal_var_names_with_index = pca_result$index %>%
      inner_join(ordinal_var_names %>% tibble(variable = .)) %>%
      transmute(variable = paste(variable, max_component_index, sep = "_")) %>%
      pull(variable)

    scaling_var_names_with_index = pca_result$index %>%
      inner_join(scaling_var_names %>% tibble(variable = .)) %>%
      transmute(variable = paste(variable, max_component_index, sep = "_")) %>%
      pull(variable)

    ordinal_var_names_for_t = ordinal_var_names_with_index %>%
      map_dfr(
        ~ {
          var_name = str_remove(.x, "_\\d+$")
          var_index = str_extract(.x, "\\d+$")
          var_def = get_variable_definitions_by_names(var_name)[[1]]
          var_level_names = names(var_def$levels)

          seq_along(var_level_names) %>%
            map_dfr(
              ~ {
                if (.x == length(var_def$levels)) {
                  return(NULL)
                }
                tibble(
                  variable = paste0(
                    var_name,
                    "_",
                    var_level_names[.x],
                    "_",
                    var_level_names[.x + 1],
                    "_",
                    var_index
                  )
                )
              }
            ) %>%
            mutate(
              row_index = row_number(),
              original_variable = var_name,
              # set initial value that spans symmetrically around 0, with the distance between levels being 2
              value = (row_index - 0.5 * length(var_level_names)) * 2
            ) %>%
            select(-row_index)
        }
      )

    ordinal_beta_t = ordinal_var_names_for_t %>%
      pmap(
        function(variable, value, ...) {
          generate_apollo_beta(
            var_array = variable,
            type = "t",
            value = value
          ) %>%
            parse(text = .) %>%
            eval()
        }
      ) %>%
      unlist()

    apollo_beta = c(
      apollo_beta,
      generate_apollo_beta(scaling_var_names_with_index, type = "d") %>%
        parse(text = .) %>%
        eval(),
      generate_apollo_beta(
        scaling_var_names_with_index,
        type = "s",
        value = 1
      ) %>%
        parse(text = .) %>%
        eval(),
      generate_apollo_beta(
        ordinal_var_names_with_index,
        type = "d",
        value = 1
      ) %>%
        parse(text = .) %>%
        eval(),
      ordinal_beta_t
    )
  }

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

  apollo_beta_str = paste0(
    'apollo_beta <- c(',
    paste0(
      names(apollo_beta),
      " = ",
      apollo_beta
    ) %>%
      paste(collapse = ",\n  "),
    '
)'
  )

  apollo_draws_str = "# No random coefficients or measurement model specified, so no draws needed"

  if (CONFIG$ICLV_SPECS$type %>% str_detect("iclv")) {
    apollo_draws_str = paste0(
      'apollo_draws <- list(
  interDrawsType = "mlhs",
  interNDraws = 100,
  interUnifDraws = c(),
  interNormDraws = c(\n',
      1:CONFIG$ICLV_SPECS$pca$dim %>%
        map(~ paste0('\t\t"n_', .x, '"')) %>%
        paste(collapse = ",\n"),
      '
  ),
  intraDrawsType = "",
  intraNDraws = 0,
  intraUnifDraws = c(),
  intraNormDraws = c()
)'
    )
  }

  apollo_randCoeff_str = "# No random coefficients specified, so no randCoeff function needed"

  if (CONFIG$ICLV_SPECS$type %>% str_detect("iclv")) {
    l_str = equation_table_a %>%
      imap_chr(
        ~ {
          paste0(
            '\trandcoeff[["lv_',
            .y,
            '"]] <- ',
            generate_equation_str(
              .x %>%
                mutate(id = paste0("a_", .y, "_", id)),
              asc = paste0("n_", .y),
              indent = 2
            )
          )
        }
      ) %>%
      paste(collapse = "\n")

    apollo_randCoeff_str = paste0(
      "apollo_randCoeff <- function(apollo_beta, apollo_inputs) {
  randcoeff <- list()\n\n",
      l_str,
      "\n\n  return(randcoeff)\n}"
    )
  }

  measurement_model_str = "# No measurement model specified, so no measurement model code needed"

  if (CONFIG$ICLV_SPECS$type %>% str_detect("iclv")) {
    measurement_model_str = paste0(
      generate_probabilities_normalDensity_settings_str(pca_result),
      "\n\n",
      generate_probabilities_p_str(pca_result)
    )
  }

  probabilities_v_str = generate_probabilities_v_str(
    equation_table_b = equation_table_b,
    equation_table_l = equation_table_l
  )

  probabilities_p_key_str = "model"
  probabilities_p_prob_str = "\t\tP <- apollo_prepareProb(P, apollo_inputs, functionality)\n\n"

  if (CONFIG$ICLV_SPECS$type %>% str_detect("iclv")) {
    probabilities_p_key_str = "choice"
    probabilities_p_prob_str = paste0(
      "\t\tP <- apollo_combineModels(P, apollo_inputs, functionality)\n",
      "\t\tP <- apollo_avgInterDraws(P, apollo_inputs, functionality)\n",
      probabilities_p_prob_str
    )
  }

  probabilities_mnl_settings_str = paste0(
    '\t\tmnl_settings <- list(\n',
    '\t\t\talternatives = c(attrition = 1, retention = 2),\n',
    '\t\t\tavail = 1,\n',
    '\t\t\tchoiceVar = ',
    get_variable_names_by_roles('dv') %>% first(),
    ',\n',
    '\t\t\tutilities = V\n',
    '\t\t)\n\n',
    '\t\tP[["',
    probabilities_p_key_str,
    '"]] <- apollo_mnl(mnl_settings, functionality)\n',
    probabilities_p_prob_str,
    '\t\treturn(P)\n}'
  )

  apollo_probabilities_str = paste0(
    'apollo_probabilities <- function(apollo_beta, apollo_inputs, functionality = "estimate") {
    apollo_attach(apollo_beta, apollo_inputs)
    on.exit(apollo_detach(apollo_beta, apollo_inputs))

    P <- list()\n\n',
    measurement_model_str,
    '\n\n',
    probabilities_v_str,
    '\n\n',
    probabilities_mnl_settings_str
  )

  output_str = paste0(
    'apollo_initialise()

apollo_control <- list(
  modelName = model_name,
  modelDescr = "",
  indivID = "meta_response_id",
  outputDirectory = output_dir,
  nCores = ',
    CONFIG$ICLV_SPECS$nCores,
    ',
  analyticGrad = FALSE
)

',
    apollo_beta_str,
    '

apollo_fixed <- c()

',
    apollo_draws_str,
    '\n\n',
    apollo_randCoeff_str,
    '

apollo_inputs <- apollo_validateInputs()

',
    apollo_probabilities_str,
    '

model <- apollo_estimate(
  apollo_beta,
  apollo_fixed,
  apollo_probabilities,
  apollo_inputs,
  estimate_settings = list(maxIterations = 1000, maxFunctionEvals = 100000, printLevel = 2)
)

apollo_saveOutput(model)
apollo_sink()
'
  )

  writeLines(
    output_str,
    con = file.path(output_dir, paste0(CONFIG$ICLV_SPECS$type, ".R"))
  )
}

generate_probabilities_normalDensity_settings_str = function(pca_result) {
  pca_result$index %>%
    filter(!is.na(max_component_index)) %>%
    rowwise() %>%
    transmute(
      meas_settings = paste0(
        "\t\tnormalDensity_settings_",
        variable,
        " = list(outcomeNormal = ",
        variable,
        ", xNormal = d_",
        variable,
        "_",
        max_component_index,
        " * lv_",
        max_component_index,
        ", mu = 0, sigma = s_",
        variable,
        "_",
        max_component_index,
        ")"
      )
    ) %>%
    pull(meas_settings) %>%
    paste(collapse = "\n")
}

generate_probabilities_p_str = function(pca_result) {
  pca_result$index %>%
    filter(!is.na(max_component_index)) %>%
    rowwise() %>%
    transmute(
      p = paste0(
        '\t\tP[["',
        variable,
        '"]] <- apollo_normalDensity(normalDensity_settings_',
        variable,
        ", functionality)"
      )
    ) %>%
    pull(p) %>%
    paste(collapse = "\n")
}

generate_probabilities_v_str = function(
  equation_table_b = NULL,
  equation_table_l = NULL
) {
  paste0(
    "\t\tV <- list()\n",
    '\t\tV[["attrition"]] <- 0\n',
    '\t\tV[["retention"]] <- ',
    generate_equation_str(
      bind_rows(
        equation_table_b %>%
          mutate(id = paste0("b_", id)),
        equation_table_l
      ),
      indent = 3
    )
  )
}

generate_equation_str <- function(
  equation_table = NULL,
  asc = "asc",
  indent = 0
) {
  if (is.null(equation_table)) {
    return(parse(text = asc))
  }

  equation_table %>%
    transmute(
      expr = paste0(
        id,
        " * ",
        condition
      ),
    ) %>%
    pull(expr) %>%
    paste(collapse = paste0(" + \n", strrep("\t", indent))) %>%
    paste0(asc, " + \n", strrep("\t", indent), .)
}

generate_apollo_beta <- function(
  var_array,
  type = NULL,
  value = 0,
  asc = NULL
) {
  prefix = NULL
  asc_str = NULL

  if (!is.null(type)) {
    prefix = paste0(type, "_")
  }

  if (!is.null(asc)) {
    asc_str <- paste0(asc, " = ", 0, ", ")
  }

  var_array %>%
    map(~ paste0(prefix, .x, " = ", value)) %>%
    paste(collapse = ", ") %>%
    paste0("c(", asc_str, ., ")")
}

generate_variable_equation_table <- function(
  variables,
  interaction_main = NULL,
  interaction_prod = NULL,
  is_prod_included = TRUE
) {
  Reduce(
    function(df, var) {
      total = df %>%
        bind_rows(
          tibble(
            id = var$id,
            level = enumerate_var_lvl(var),
            interaction = case_when(
              var$id %in% interaction_main ~ "main",
              var$id %in% interaction_prod ~ "prod",
              TRUE ~ NA_character_
            ),
          )
        )
    },
    variables,
    init = tibble()
  ) %>%
    mutate(
      condition = case_when(
        is.na(level) ~ id,
        TRUE ~ paste0("(", id, " == ", level, ")")
      ),
      id = case_when(
        is.na(level) ~ id,
        TRUE ~ paste0(id, "_", level)
      )
    ) %>%
    {
      base_tbl <- .
      main_tbl <- base_tbl %>% filter(interaction == "main")
      prod_tbl <- base_tbl %>% filter(interaction == "prod")

      tidyr::crossing(
        main_tbl %>% select(main_id = id, main_condition = condition),
        prod_tbl %>% select(prod_id = id, prod_condition = condition)
      ) %>%
        transmute(
          id = paste0(main_id, "_x_", prod_id),
          condition = case_when(
            is.na(main_condition) & is.na(prod_condition) ~ NA_character_,
            is.na(main_condition) ~ prod_condition,
            is.na(prod_condition) ~ main_condition,
            TRUE ~ paste0(main_condition, " * ", prod_condition)
          ),
        ) %>%
        bind_rows(
          base_tbl %>%
            filter(
              interaction != "prod" | is_prod_included
            ) %>%
            select(id, condition)
        )
    }
}
