output_model_results_to_xlsx = function(
  model,
  output_dir
) {
  model_output = model %>%
    apollo_modelOutput(
      modelOutput_settings = list(
        printPVal = 2
      )
    ) %>%
    as_tibble(rownames = "parameter") %>%
    rename("Rob.p(2-sided)" = V7) %>%
    select(parameter, Estimate, starts_with("Rob"))

  wb = createWorkbook()
  addWorksheet(wb, "model_output")
  writeData(wb, "model_output", model_output)

  get_label_by_var_name_and_level = function(var_name, level) {
    if (is.na(var_name) || is.na(level)) {
      return(NA_character_)
    }
    var_info <- CONFIG$VARIABLES %>%
      keep(
        ~ .x$id == var_name
      ) %>%
      first()
    if (is.null(var_info) || is.null(var_info$levels)) {
      return(NA_character_)
    }
    var_info$levels[[as.character(level)]] %||% NA_character_
  }

  formatted_model_output_base = model_output %>%
    mutate(
      estimate_formatted = sprintf("%.3f", Estimate),
      estimate_formatted = if_else(
        Estimate > 0,
        paste0(" ", estimate_formatted),
        estimate_formatted
      ),
      estimate_formatted = case_when(
        `Rob.p(2-sided)` < 0.01 ~ paste0("*** ", estimate_formatted),
        `Rob.p(2-sided)` < 0.05 ~ paste0("** ", estimate_formatted),
        `Rob.p(2-sided)` < 0.1 ~ paste0("* ", estimate_formatted),
        TRUE ~ estimate_formatted
      ),
      # mismatch between variable names in model output and config
      # todo: fix the root cause of this mismatch
      parameter = parameter %>%
        str_replace("eng_sentiment", "eng_survey_sentiment"),
      var = case_when(
        parameter == "asc" ~ "asc",
        str_detect(parameter, "^l_") ~ str_extract(parameter, "^l_[^_]+") %>%
          str_remove("^l_"),
        str_detect(
          parameter,
          str_c(map_chr(CONFIG$VARIABLES, "id"), collapse = "|")
        ) ~ str_extract(
          parameter,
          str_c(map_chr(CONFIG$VARIABLES, "id"), collapse = "|")
        ),
        TRUE ~ NA_character_
      ),
      interaction = case_when(
        str_detect(parameter, "_x_") ~ {
          raw <- str_remove(str_extract(parameter, "_x_.*"), "^_x_")
          map2_chr(
            str_remove(raw, "_\\d+$"),
            str_extract(raw, "\\d+$"),
            get_label_by_var_name_and_level
          )
        },
        TRUE ~ "main"
      ),
      type = {
        var_lookup <- set_names(
          map_chr(CONFIG$VARIABLES, "type"),
          map_chr(CONFIG$VARIABLES, "id")
        )
        case_when(
          str_detect(var, "^asc$") ~ "asc",
          str_detect(var, "^lv") ~ "numeric-latent",
          TRUE ~ var_lookup[var]
        )
      },
      base_raw = {
        var_bases <- set_names(
          map_chr(CONFIG$VARIABLES, ~ as.character(.x$base %||% NA_character_)),
          map_chr(CONFIG$VARIABLES, "id")
        )
        raw <- var_bases[var]
        if_else(duplicated(var) | is.na(var), NA_character_, raw)
      },
      base_label = {
        var_levels <- map(
          CONFIG$VARIABLES,
          ~ if (!is.null(.x$levels)) {
            set_names(unlist(.x$levels), names(.x$levels))
          } else {
            NULL
          }
        ) %>%
          set_names(map_chr(CONFIG$VARIABLES, "id"))
        var_bases <- set_names(
          map_chr(CONFIG$VARIABLES, ~ as.character(.x$base %||% NA_character_)),
          map_chr(CONFIG$VARIABLES, "id")
        )
        label <- map2_chr(var, var_bases[var], function(v, b) {
          if (is.na(v) || is.na(b)) {
            return(NA_character_)
          }
          lvls <- var_levels[[v]]
          if (is.null(lvls)) {
            return(NA_character_)
          }
          lvls[[b]] %||% NA_character_
        })
        if_else(duplicated(var) | is.na(var), NA_character_, label)
      },
      level_raw = if_else(
        type %in% c("ordinal", "categorical"),
        str_extract(parameter, "(?<=_)\\d+$"),
        NA_character_
      ),
      level_label = {
        var_levels <- map(
          CONFIG$VARIABLES,
          ~ if (!is.null(.x$levels)) {
            set_names(unlist(.x$levels), names(.x$levels))
          } else {
            NULL
          }
        ) %>%
          set_names(map_chr(CONFIG$VARIABLES, "id"))
        map2_chr(var, level_raw, function(v, l) {
          if (is.na(v) || is.na(l)) {
            return(NA_character_)
          }
          lvls <- var_levels[[v]]
          if (is.null(lvls)) {
            return(NA_character_)
          }
          lvls[[l]] %||% NA_character_
        })
      }
    ) %>%
    select(-Estimate, -starts_with("Rob"))

  formatted_model_output_choice = formatted_model_output_base %>%
    filter(parameter %>% str_detect("^(asc|b_|l_)")) %>%
    select(-parameter, -level_raw, -base_raw) %>%
    pivot_wider(
      names_from = interaction,
      values_from = estimate_formatted
    )

  formatted_model_output_measurement = formatted_model_output_base %>%
    filter(parameter %>% str_detect("^(d|s|c|m)_")) %>%
    mutate(
      role = parameter %>% str_extract("^[dscm]"),
      component = parameter %>% str_extract("\\d+$") %>% as.integer(),
      description = map_chr(
        var,
        \(var_id) {
          CONFIG$VARIABLES %>%
            keep(
              ~ .x$id == var_id
            ) %>%
            first() %>%
            pluck("label")
        }
      )
    ) %>%
    arrange(component) %>%
    select(
      var,
      role,
      estimate_formatted,
      component,
      description,
      -level_raw,
      -base_raw
    ) %>%
    pivot_wider(
      names_from = role,
      values_from = estimate_formatted
    )

  formatted_model_output_structural = formatted_model_output_base %>%
    filter(parameter %>% str_detect("^a_")) %>%
    mutate(
      var = factor(var, levels = map_chr(CONFIG$VARIABLES, "id")),
      latent_var = parameter %>% str_extract("^a_a.") %>% str_remove("^a_")
    ) %>%
    arrange(var, level_raw) %>%
    group_by(var) %>%
    fill(base_raw, base_label) %>%
    select(-parameter, -interaction, -level_raw, -base_raw) %>%
    pivot_wider(
      names_from = latent_var,
      values_from = estimate_formatted
    ) %>%
    # reorder latent variable columns alphabetically
    select(var, type, base_label, level_label, sort(tidyselect::peek_vars()))

  addWorksheet(wb, "choice_model")
  addWorksheet(wb, "measurement_model")
  addWorksheet(wb, "structural_model")
  writeData(wb, "choice_model", formatted_model_output_choice)
  writeData(wb, "measurement_model", formatted_model_output_measurement)
  writeData(wb, "structural_model", formatted_model_output_structural)

  saveWorkbook(wb, file.path(output_dir, "model_output.xlsx"), overwrite = TRUE)
}
