identify_measurement_model <- function(database, output_dir) {
  if (!dir.exists(file.path(output_dir, "factor"))) {
    dir.create(file.path(output_dir, "factor"), showWarnings = FALSE)
  }

  factor_data <- database %>%
    # Keep columns that have variance more than 0 for the numeric columns and ResponseId
    select(
      meta_response_id,
      get_variable_names_by_roles(c(
        "flex_ivs",
        "fixed_indicators"
      ))
    )

  factor_result <- run_pca(
    factor_data,
    nfactors = CONFIG$ICLV_SPECS$factor_analysis$nfactors,
    output_dir
  )

  output_pca_loadings(output_dir)

  return(factor_result)
}

run_pca <- function(factor_data, nfactors, output_dir) {
  is_done <- F
  columns_original <- colnames(factor_data) %>%
    setdiff("meta_response_id")
  columns <- columns_original

  while (is_done == F) {
    cat(
      paste0(
        "Executing factor analysis with columns: ",
        paste(columns, collapse = ", "),
        "\n",
        "Number of factors: ",
        nfactors,
        "\n"
      )
    )

    factor_matrix_selected <- factor_data %>%
      select(all_of(columns)) %>%
      mutate(
        across(where(is.labelled), as.factor)
      )

    cor_matrix_selected = hetcor(factor_matrix_selected %>% as.data.frame())

    cor_matrix_selected$correlations %>%
      write.table(
        file = file.path(
          output_dir,
          "factor",
          paste0(nfactors, "_correlation_matrix.csv")
        ),
        sep = ",",
        row.names = TRUE
      )

    factor_result <- tryCatch(
      {
        pca(
          cor_matrix_selected$correlations,
          nfactors,
          rotate = "varimax",
          n.obs = nrow(factor_matrix_selected)
        )
      },
      error = function(e) {
        cat(
          "Error in factor analysis: ",
          e$message,
          "\nSkipping this configuration.\n"
        )
        NULL
      }
    )

    if (is.null(factor_result)) {
      return()
    }

    large_columns <- factor_result$loadings[] %>%
      as_tibble() %>%
      mutate(row_number = columns) %>%
      filter(if_any(where(is.numeric), ~ abs(.x) >= 0.3)) %>%
      pull(row_number)

    if (length(large_columns) == length(columns)) {
      is_done <- TRUE
    } else {
      columns <- large_columns
    }
  }

  factor_score <- bind_cols(
    factor_data %>% select(meta_response_id),
    factor.scores(
      factor_matrix_selected %>% data.matrix(),
      factor_result
    )$scores %>%
      as_tibble()
  )

  # Write eigenvalues and fa.parallel plot to the dist files
  # write.table(
  #   enframe(factor_result$values, name = "n", value = "eigenvalue"),
  #   file = file.path(output_dir, "factor", "eigenvalues.csv"),
  #   sep = ",",
  #   row.names = FALSE
  # )

  # png(
  #   file.path(output_dir, "factor", "fa.parallel.png"),
  #   width = 1200,
  #   height = 900,
  #   res = 100
  # )
  # fa.parallel(
  #   factor_data %>% select(-meta_response_id),
  #   fm = "pa"
  # )
  # dev.off()

  vars <- factor_result$Vaccounted[2:3, ] %>%
    as_tibble() %>%
    mutate(
      label = c(
        "Variance explained (Share)",
        "Cumulative variance explained (Share)"
      )
    ) %>%
    select(label, everything())

  write.table(
    factor_score,
    file = file.path(output_dir, "factor", paste0(nfactors, "_score.csv")),
    sep = ",",
    row.names = FALSE
  )

  loadings_formatted = factor_result$loadings[] %>%
    unclass() %>%
    as_tibble(rownames = "variable") %>%
    mutate(
      max_component_index = names(select(., -variable))[
        max.col(
          abs(
            select(
              .,
              -variable
            )
          )
        )
      ] %>%
        str_remove("\\w{2}")
    )

  loadings_formatted_selected = tibble(
    "variable" = columns_original,
    "label" = get_variable_definitions_by_names(columns_original) %>%
      map_chr(
        ~ {
          .x$label
        }
      )
  ) %>%
    left_join(
      loadings_formatted,
      by = "variable"
    )

  loadings_formatted_selected %>%
    bind_rows(
      tibble(
        variable = "",
        label = ""
      ),
      vars
    ) %>%
    write.table(
      file = file.path(output_dir, "factor", paste0(nfactors, "_loadings.csv")),
      sep = ",",
      na = "",
      row.names = FALSE
    )

  return(
    list(
      scores = factor_score,
      index = loadings_formatted_selected %>%
        select(variable, max_component_index)
    )
  )
}
