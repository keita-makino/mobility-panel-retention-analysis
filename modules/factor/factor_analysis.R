factor_analysis <- function(factor_data, n_factors, type = "PCA") {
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
        n_factors,
        "\n",
        "Type: ",
        type,
        "\n"
      )
    )

    factor_matrix_selected <- factor_data %>% select(all_of(columns))

    factor_result <- tryCatch(
      {
        if (type == "PCA") {
          pca(
            factor_matrix_selected,
            nfactors = n_factors,
            rotate = "varimax"
          )
        } else if (type == "PAF") {
          fa(
            factor_matrix_selected,
            nfactors = n_factors,
            rotate = "varimax",
            fm = "pa",
            SMC = FALSE,
            scores = "tenBerge",
            max.iter = 2000,
            warnings = TRUE
          )
        }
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
      factor_matrix_selected,
      factor_result
    )$scores %>%
      as_tibble()
  )

  factor_result$values

  fa.parallel(factor_matrix_selected, fm = "pa")

  vars <- factor_result$Vaccounted[2:3, ] %>%
    as_tibble() %>%
    mutate(
      label = c(
        "Variance explained (Share)",
        "Cumulative variance explained (Share)"
      ),
      question = ""
    ) %>%
    select(label, question, everything())

  write.table(
    factor_score,
    file = file.path(
      "dist",
      "factor",
      paste0(type, "_", n_factors, "_score.csv")
    ),
    sep = ",",
    row.names = FALSE
  )

  loadings_formatted <- factor_result$loadings[] %>%
    unclass() %>%
    as_tibble(rownames = "label") %>%
    mutate(
      max_factor_index = {
        tibble(.) %>%
          pivot_longer(
            matches("\\w{2}\\d"),
            names_to = "factor",
            values_to = "loading"
          ) %>%
          group_by(label) %>%
          slice_max(abs(loading), n = 1) %>%
          ungroup() %>%
          mutate(factor_index = str_extract(factor, "\\d+")) %>%
          pull(factor_index)
      }
    )

  tibble(
    "label" = columns_original,
    "question" = columns_original %>%
      map_chr(~ CONFIG$LABELS$attitudes[[.x]] %||% "")
  ) %>%
    left_join(
      loadings_formatted,
      by = "label"
    ) %>%
    bind_rows(
      tibble(
        label = "",
        question = ""
      ),
      vars
    ) %>%
    write.table(
      file = file.path(
        "dist",
        "factor",
        paste0(type, "_", n_factors, "_loadings.csv")
      ),
      sep = ",",
      na = "",
      row.names = FALSE
    )

  return(NULL)
}
