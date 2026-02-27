structural_regression <- function(database) {
  p_threshold <- CONFIG$ICLV_SPECS$structural_significance_threshold
  if (is.null(p_threshold)) {
    p_threshold <- 0.01
  }

  require_sign_consistency <-
    CONFIG$ICLV_SPECS$structural_require_sign_consistency
  if (is.null(require_sign_consistency)) {
    require_sign_consistency <- TRUE
  }

  effect_threshold <- CONFIG$ICLV_SPECS$structural_effect_threshold

  factors_score <- read_csv(
    file.path(
      "dist",
      "factor",
      paste0(
        CONFIG$ICLV_SPECS$factor_type,
        "_",
        CONFIG$ICLV_SPECS$n_factors,
        "_score.csv"
      )
    )
  ) %>%
    filter(meta_response_id %>% str_detect("^\\w{1,2}_")) %>%
    rename_all(str_replace, "\\w{2}(\\d)", "fa_\\1")

  df_lm <- database %>%
    left_join(factors_score, by = "meta_response_id")

  # Create directory if not exists
  if (!dir.exists(file.path("dist", "iclv", "structural"))) {
    dir.create(file.path("dist", "iclv", "structural"), showWarnings = FALSE)
  }

  # Remove existing files in the structural directory
  for (name in list.files(file.path("dist", "iclv", "structural"))) {
    file.remove(file.path("dist", "iclv", "structural", name))
  }

  significant_variables <- list()

  for (i in 1:CONFIG$ICLV_SPECS$n_factors) {
    equation_table <- generate_variable_equation_table() %>%
      filter(id %>% str_remove("_\\d+$") %in% CONFIG$ICLV_SPECS$structural_iv)

    formula_str <- equation_table %>%
      pull(condition) %>%
      paste(collapse = " + ") %>%
      paste0("fa_", i, " ~ ", .)

    coefs <- lm(
      as.formula(formula_str),
      data = df_lm
    ) %>%
      summary() %>%
      .$coefficients

    rnames <- rownames(coefs) %>% str_replace("TRUE", "")
    print(i)
    coef <- coefs %>%
      as_tibble() %>%
      rownames_to_column("variable") %>%
      mutate(variable = rnames)

    # Export the whole table to CSV
    write_csv(
      coef,
      file.path(
        "dist",
        "iclv",
        "structural",
        paste0("fa_", i, "_table.csv")
      )
    )

    significant_variables[[as.character(i)]] <- coef %>%
      filter(variable != "(Intercept)") %>%
      mutate(
        base_variable = case_when(
          str_detect(variable, "==") ~
            str_match(variable, "\\(?([A-Za-z0-9_]+)\\s*==")[, 2],
          TRUE ~ variable
        ),
        base_variable = coalesce(base_variable, variable),
        is_significant = `Pr(>|t|)` < p_threshold,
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
      "settings",
      "generated",
      "structural.json"
    ),
    auto_unbox = TRUE,
    pretty = TRUE
  )

  return(significant_variables)
}
