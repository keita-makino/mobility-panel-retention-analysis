run_factor_analysis <- function(database) {
  factor_data <- database %>%
    # Keep columns that have variance more than 0 for the numeric columns and ResponseId
    select(meta_response_id, starts_with("att_"))

  factor_result <- pca(
    factor_data %>% select(-meta_response_id),
    nfactors = 3,
    rotate = "none"
  )

  # Write eigenvalues and fa.parallel plot to the dist files
  write.table(
    enframe(factor_result$values, name = "n", value = "eigenvalue"),
    file = file.path("dist", "factor", "eigenvalues.csv"),
    sep = ",",
    row.names = FALSE
  )

  png(
    file.path("dist", "factor", "fa.parallel.png"),
    width = 1200,
    height = 900,
    res = 100
  )
  fa.parallel(
    factor_data %>% select(-meta_response_id),
    fm = "pa"
  )
  dev.off()

  for (n_factors in 3:7) {
    factor_analysis(factor_data, n_factors, "PCA")
    factor_analysis(factor_data, n_factors, "PAF")
  }

  output_factor_results()
}
