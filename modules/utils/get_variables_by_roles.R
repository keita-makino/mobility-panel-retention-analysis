get_variable_names_by_roles <- function(
  roles = NULL,
  model_specs = CONFIG$ICLV_SPECS
) {
  if (is.null(roles)) {
    warning("No roles provided. Returning NULL.")
    return(NULL)
  }
  return(
    model_specs$variables[roles] %>%
      unlist() %>%
      unname()
  )
}

get_variable_definitions_by_names = function(variable_names = NULL) {
  if (is.null(variable_names)) {
    warning("No variable names provided. Returning NULL.")
    return(NULL)
  }
  return(
    CONFIG$VARIABLES %>%
      keep(~ .x$id %in% variable_names)
  )
}
