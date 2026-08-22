run_pca <- function(pca_data, target_dim, output_dir, prefix = "") {
  is_done <- F
  columns_original <- colnames(pca_data) %>%
    setdiff("meta_response_id")
  columns <- columns_original

  if (!dir.exists(file.path(output_dir, "pca"))) {
    dir.create(file.path(output_dir, "pca"), showWarnings = FALSE)
  }

  while (is_done == F) {
    cat(
      paste0(
        "Executing pca with columns: ",
        paste(columns, collapse = ", "),
        "\n",
        "Dim: ",
        target_dim,
        "\n"
      )
    )

    pca_matrix_selected <- pca_data %>%
      select(all_of(columns)) %>%
      mutate(
        across(where(is.labelled), as.factor)
      )

    cor_matrix_selected <- hetcor(pca_matrix_selected %>% as.data.frame())

    if (
      any(
        eigen(cor_matrix_selected$correlations)$values <= 0
      )
    ) {
      cor_matrix_selected$correlations <- Matrix::nearPD(
        cor_matrix_selected$correlations,
        corr = TRUE
      )$mat %>%
        as.matrix()
    }

    cor_matrix_selected$correlations %>%
      write.table(
        file = file.path(
          output_dir,
          "pca",
          paste(prefix, target_dim, "correlation_matrix.csv", sep = "_")
        ),
        sep = ",",
        row.names = TRUE
      )

    pca_result <- tryCatch(
      {
        pca(
          cor_matrix_selected$correlations,
          target_dim,
          rotate = "varimax",
          n.obs = nrow(pca_matrix_selected)
        )
      },
      error = function(e) {
        cat(
          "Error in pca analysis: ",
          e$message,
          "\nSkipping this configuration.\n"
        )
        NULL
      }
    )

    if (is.null(pca_result)) {
      return()
    }

    large_columns <- pca_result$loadings[] %>%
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

  pca_score <- bind_cols(
    pca_data %>% select(meta_response_id),
    factor.scores(
      pca_matrix_selected %>% data.matrix(),
      pca_result
    )$scores %>%
      as_tibble()
  )

  write.table(
    enframe(pca_result$values, name = "n", value = "eigenvalue"),
    file = file.path(
      output_dir,
      "pca",
      paste(prefix, "eigenvalues.csv", sep = "_")
    ),
    sep = ",",
    row.names = FALSE
  )

  png(
    file.path(output_dir, "pca", paste(prefix, "fa.parallel.png", sep = "_")),
    width = 1200,
    height = 900,
    res = 100
  )
  fa.parallel(
    pca_data %>% select(-meta_response_id),
    fm = "pa"
  )
  dev.off()

  vars <- pca_result$Vaccounted[2:3, ] %>%
    as_tibble() %>%
    mutate(
      label = c(
        "Variance explained (Share)",
        "Cumulative variance explained (Share)"
      )
    ) %>%
    select(label, everything())

  write.table(
    pca_score,
    file = file.path(
      output_dir,
      "pca",
      paste(prefix, target_dim, "score.csv", sep = "_")
    ),
    sep = ",",
    row.names = FALSE
  )

  loadings_formatted <- pca_result$loadings[] %>%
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

  loadings_formatted_selected <- tibble(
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
      file = file.path(
        output_dir,
        "pca",
        paste(prefix, target_dim, "loadings.csv", sep = "_")
      ),
      sep = ",",
      na = "",
      row.names = FALSE
    )

  return(
    list(
      scores = pca_score,
      index = loadings_formatted_selected %>%
        select(variable, max_component_index)
    )
  )
}
