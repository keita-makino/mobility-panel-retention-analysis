identify_measurement_model <- function(database, output_dir) {
  if (!dir.exists(file.path(output_dir, "pca"))) {
    dir.create(file.path(output_dir, "pca"), showWarnings = FALSE)
  }

  pca_data <- database %>%
    # Keep columns that have variance more than 0 for the numeric columns and ResponseId
    select(
      meta_response_id,
      get_variable_names_by_roles(c(
        "flex_ivs",
        "fixed_indicators"
      ))
    )

  pca_result <- run_pca(
    pca_data,
    target_dim = CONFIG$ICLV_SPECS$pca$dim,
    output_dir
  )

  output_pca_loadings(output_dir)

  return(pca_result)
}
