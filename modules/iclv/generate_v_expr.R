generate_v_expr <- function(equation_table, asc = "asc") {
  equation_table %>%
    transmute(
      expr = paste0(
        id,
        " * ",
        condition
      ),
    ) %>%
    pull(expr) %>%
    paste(collapse = " + ") %>%
    paste0(asc, " + ", .) %>%
    parse(text = .)
}
