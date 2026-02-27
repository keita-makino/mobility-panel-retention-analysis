generate_apollo_beta <- function(var_array, type = "b", value = 0) {
  var_array %>%
    map(~ paste0(type, "_", .x, " = ", value)) %>%
    paste(collapse = ", ") %>%
    paste0("c(asc = 0, ", ., ")")
}
