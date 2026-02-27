generate_variable_equation_table <- function(
  variables = CONFIG$VARIABLES$ivs,
  interaction_main = NULL,
  interaction_prod = NULL
) {
  Reduce(
    function(df, var) {
      total = df %>%
        bind_rows(
          tibble(
            id = var$id,
            level = enumerate_var_lvl(var),
            interaction = case_when(
              var$id %in% interaction_main ~ "main",
              var$id %in% interaction_prod ~ "prod",
              TRUE ~ NA_character_
            ),
          )
        )
    },
    variables,
    init = tibble()
  ) %>%
    mutate(
      condition = case_when(
        is.na(level) ~ id,
        TRUE ~ paste0("(", id, " == ", level, ")")
      ),
      id = case_when(
        is.na(level) ~ id,
        TRUE ~ paste0(id, "_", level)
      )
    ) %>%
    {
      base_tbl <- .
      main_tbl <- base_tbl %>% filter(interaction == "main")
      prod_tbl <- base_tbl %>% filter(interaction == "prod")

      tidyr::crossing(
        main_tbl %>% select(main_id = id, main_condition = condition),
        prod_tbl %>% select(prod_id = id, prod_condition = condition)
      ) %>%
        transmute(
          id = paste0(main_id, "_x_", prod_id),
          condition = case_when(
            is.na(main_condition) & is.na(prod_condition) ~ NA_character_,
            is.na(main_condition) ~ prod_condition,
            is.na(prod_condition) ~ main_condition,
            TRUE ~ paste0(main_condition, " * ", prod_condition)
          ),
        ) %>%
        bind_rows(base_tbl %>% select(id, condition)) %>%
        arrange(id)
    }
}
