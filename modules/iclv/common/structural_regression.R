structural_regression <- function(
  database_with_scores,
  output_dir,
  variables,
  model_specs = CONFIG$ICLV_SPECS
) {
  p_threshold <- model_specs$structural$significance_threshold
  if (is.null(p_threshold)) {
    p_threshold <- 0.01
  }

  require_sign_consistency <-
    model_specs$structural$require_sign_consistency
  if (is.null(require_sign_consistency)) {
    require_sign_consistency <- TRUE
  }

  effect_threshold <- model_specs$structural$effect_threshold

  # Create directory if not exists
  if (!dir.exists(file.path(output_dir, "structural"))) {
    dir.create(
      file.path(output_dir, "structural"),
      showWarnings = FALSE
    )
  }

  # Remove existing files in the structural directory
  for (name in list.files(file.path(
    output_dir,
    "structural"
  ))) {
    file.remove(file.path(output_dir, "structural", name))
  }

  significant_variables <- list()

  structural_ivs <- get_variable_names_by_roles(
    c("structural_ivs"),
    model_specs = model_specs
  )

  for (variable in variables) {
    print(paste("Running structural regression for variable:", variable))

    equation_table <- generate_variable_equation_table(
      variable = structural_ivs %>% get_variable_definitions_by_names()
    )

    formula_str <- equation_table %>%
      pull(condition) %>%
      paste(collapse = " + ") %>%
      paste0(variable, " ~ ", .)

    if (variable %>% str_detect("RC")) {
      family = gaussian()
      glm_data = database_with_scores
    } else {
      family = binomial()
      glm_data = database_with_scores %>%
        mutate(
          !!sym(variable) := !!sym(variable) == 2
        )
    }

    coefs <- glm(
      as.formula(formula_str),
      data = glm_data,
      family = family
    ) %>%
      summary() %>%
      .$coefficients

    rnames <- rownames(coefs) %>% str_replace("TRUE", "")
    coef <- coefs %>%
      as_tibble() %>%
      rownames_to_column("variable") %>%
      rename_all(
        # convert Pr(>|\\w|) to P
        ~ str_replace_all(
          .,
          c(
            "Pr\\(>\\|\\w\\|\\)" = "P"
          )
        )
      ) %>%
      mutate(variable = rnames)

    # Export the whole table to CSV
    write_csv(
      coef,
      file.path(
        output_dir,
        "structural",
        paste0(variable, "_table.csv")
      )
    )

    significant_variables[[variable]] <- coef %>%
      filter(variable != "(Intercept)") %>%
      mutate(
        base_variable = case_when(
          str_detect(variable, "==") ~
            str_match(variable, "\\(?([A-Za-z0-9_]+)\\s*==")[, 2],
          TRUE ~ variable
        ),
        base_variable = coalesce(base_variable, variable),
        is_significant = P < p_threshold,
        effect_size = abs(Estimate),
        effect_sign = sign(Estimate)
      ) %>%
      group_by(base_variable) %>%
      summarise(
        has_significant = any(is_significant),
        max_effect_size = max(effect_size, na.rm = TRUE),
        sign_consistent = {
          sig_signs <- effect_sign[is_significant]
          length(sig_signs) <= 1 || n_distinct(sig_signs) == 1
        },
        .groups = "drop"
      ) %>%
      filter(has_significant) %>%
      {
        if (require_sign_consistency) {
          filter(., sign_consistent)
        } else {
          .
        }
      } %>%
      {
        if (is.null(effect_threshold)) {
          .
        } else {
          filter(., max_effect_size >= effect_threshold)
        }
      } %>%
      pull(base_variable)
  }

  # Export the significant variables to the structural.json file
  write_json(
    significant_variables,
    file.path(
      output_dir,
      "structural",
      "structural.json"
    ),
    auto_unbox = TRUE,
    pretty = TRUE
  )

  return(significant_variables)
}
