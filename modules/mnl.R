mnl <- function(database) {
  model_name <- "mnl"
  output_dir <- file.path("dist", "mnl")

  # Create output directory if it doesn't exist
  if (!dir.exists(output_dir)) {
    dir.create(output_dir, recursive = TRUE)
  }

  # Move existing output files to an archive subdirectory with a timestamp
  timestamp <- format(Sys.time(), "%Y%m%d_%H%M")
  archive_dir <- file.path(output_dir, "archive", timestamp)
  if (dir.exists(output_dir)) {
    existing_files <- list.files(output_dir, full.names = TRUE)
    existing_files <- existing_files[!dir.exists(existing_files)]

    # Skip archiving when there are no files at the root of output_dir
    if (length(existing_files) > 0 && !dir.exists(archive_dir)) {
      dir.create(archive_dir, recursive = TRUE)
      file.copy(existing_files, archive_dir)
      file.remove(existing_files)
    }
  }

  apollo_initialise()

  apollo_control <- list(
    modelName = model_name,
    modelDescr = "",
    indivID = "meta_response_id",
    outputDirectory = output_dir,
    nCores = 1
  )
  assign("apollo_control", apollo_control, envir = globalenv())

  equation_table <- generate_variable_equation_table(
    interaction_main = CONFIG$ICLV_SPECS$choice_interaction_main,
    interaction_prod = CONFIG$ICLV_SPECS$choice_interaction_prod
  )

  apollo_beta <- eval(
    parse(
      text = generate_apollo_beta(equation_table$id)
    )
  )
  assign("apollo_beta", apollo_beta, envir = globalenv())

  apollo_fixed <- c()
  assign("apollo_fixed", apollo_fixed, envir = globalenv())

  apollo_inputs <- apollo_validateInputs()

  apollo_probabilities <-
    function(apollo_beta, apollo_inputs, functionality = "estimate") {
      apollo_attach(apollo_beta, apollo_inputs)
      on.exit(apollo_detach(apollo_beta, apollo_inputs))

      P <- list()

      # Choice Model Utilities
      V <- list()
      V[["attrition"]] <- 0

      V[["retention"]] <- eval(
        generate_v_expr(
          equation_table %>%
            mutate(id = paste0("b_", id))
        )
      )

      mnl_settings <- list(
        alternatives = c(attrition = 1, retention = 2),
        avail = 1,
        choiceVar = dv_retention,
        utilities = V
      )

      P[["model"]] <- apollo_mnl(mnl_settings, functionality)

      P <- apollo_prepareProb(P, apollo_inputs, functionality)

      return(P)
    }

  model <- apollo_estimate(
    apollo_beta,
    apollo_fixed,
    apollo_probabilities,
    apollo_inputs,
    estimate_settings = list(maxIterations = 1000, printLevel = 2)
  )

  apollo_saveOutput(model)
  apollo_sink()

  output_text <- capture.output(
    model %>%
      apollo_modelOutput(modelOutput_settings = list(printPVal = 2))
  )

  rows <- c(grep("Estimates:", output_text), length(output_text))
  estimates_text <- output_text[(rows[1] + 1):(rows[2] - 1)] %>%
    str_replace_all("\\s+", "\t")

  model_results_df <- estimates_text %>%
    paste(collapse = "\n") %>%
    read.delim(text = ., sep = "\t", stringsAsFactors = FALSE) %>%
    as_tibble()

  colnames(model_results_df) <- c(
    "term",
    "estimate",
    "std_error",
    "t_statistic",
    "p_value",
    "rob_std_error",
    "rob_t_statistic",
    "rob_p_value"
  )

  model_results_df <- model_results_df %>%
    mutate(
      across(
        c(
          estimate,
          std_error,
          t_statistic,
          p_value,
          rob_std_error,
          rob_t_statistic,
          rob_p_value
        ),
        ~ as.numeric(.)
      )
    )

  write.table(
    model_results_df,
    file.path(output_dir, paste0(model_name, "_coefs.csv")),
    sep = ",",
    row.names = FALSE,
    col.names = TRUE
  )

  # Write metadata used for the model estimation to a JSON file for future reference
  list(
    date = timestamp,
    model_name = model_name,
    CONFIG %>%
      keep(names(.) %in% c("VARIABLES", "ICLV_SPECS")) %>%
      jsonlite::write_json(
        file.path(output_dir, paste0(model_name, "_specs.json")),
        pretty = TRUE,
        auto_unbox = TRUE
      )
  )
}
