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
    generate_apollo_file(database, model_name, output_dir)

    source(file.path(output_dir, CONFIG$ICLV_SPECS$type %>% paste0(".R")))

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
