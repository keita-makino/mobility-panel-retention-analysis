output_coefs = function(model, output_dir) {
  model_name = model$apollo_control$modelName
  output_dir = model$apollo_control$outputDirectory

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

  wb = createWorkbook()
  addWorksheet(wb, model_name)

  pos = list(
    x = 1,
    y = 1
  )

  choice_ivs <- CONFIG$VARIABLES %>%
    keep(~ startsWith(.x$id, "iv_")) %>%
    map_chr(~ .x$id)

  wb_df = model_results_df %>%
    select(term, estimate, rob_p_value) %>%
    mutate(
      category = case_when(
        str_starts(term, "asc") ~ "choice",
        str_starts(term, "b_") ~ "choice",
        str_starts(term, "l_") ~ "choice",
        str_starts(term, "d_") ~ "measurement",
        str_starts(term, "s_") ~ "measurement",
        str_starts(term, "a\\d+_") ~ "structural"
      ),
      sig = case_when(
        rob_p_value < 0.01 ~ "***",
        rob_p_value < 0.05 ~ "** ",
        rob_p_value < 0.1 ~ "*  ",
        rob_p_value < 0.2 ~ ".  ",
        T ~ ""
      ),
      value = case_when(
        sig != "" & estimate > 0 ~ str_trim(sprintf("%s  %.3f", sig, estimate)),
        sig != "" ~ str_trim(sprintf("%s %.3f", sig, estimate)),
        TRUE ~ paste0("\u00a0", sprintf("%.3f", estimate))
      ),
      interaction = if_else(
        term %>% str_detect("_x_"),
        term %>% str_remove(".*_x_"),
        NA_character_
      ),
      interaction_var = interaction %>%
        str_sub(1, interaction %>% str_length() - 2),
      interaction_level = interaction %>% str_sub(-1, -1),
      term = term %>%
        str_remove("_x_.*")
    ) %>%
    select(term, category, value, interaction_level) %>%
    pivot_wider(names_from = interaction_level, values_from = value) %>%
    rename(
      variable = term,
      base = `NA`,
      int_2 = `2`,
      int_3 = `3`,
      int_4 = `4`
    )

  wb_df_choice = wb_df %>%
    filter(category == "choice") %>%
    mutate(
      sort_order = case_when(
        variable == "asc" ~ 0,
        TRUE ~ coalesce(
          match(
            str_extract(variable, paste(choice_ivs, collapse = "|")),
            choice_ivs
          ),
          .Machine$integer.max
        )
      )
    ) %>%
    arrange(sort_order, variable) %>%
    select(-category, -sort_order)

  pos = write_estimates(wb, model_name, wb_df_choice, pos, type = "Choice")

  wb_df_structural = wb_df %>%
    filter(category == "structural") %>%
    select(-category) %>%
    select(where(~ !all(is.na(.)))) %>%
    mutate(
      latent_id = variable %>%
        str_extract("^a\\d+") %>%
        str_remove("a"),
      variable = variable %>%
        str_remove("^a\\d+_")
    ) %>%
    pivot_wider(
      names_from = latent_id,
      values_from = base,
      names_prefix = "lv_"
    )

  pos = write_estimates(
    wb,
    model_name,
    wb_df_structural,
    pos,
    type = "Structural"
  )

  wb_df_measurement = wb_df %>%
    filter(category == "measurement") %>%
    select(-category) %>%
    select(where(~ !all(is.na(.)))) %>%
    mutate(
      type = case_when(
        str_starts(variable, "d_") ~ "delta",
        str_starts(variable, "s_") ~ "sigma"
      ),
      statement = CONFIG$VARIABLES %>%
        keep(~ startsWith(.x$id, "att_")) %>%
        set_names(map_chr(., ~ .x$id)) %>%
        map_chr(~ .x$label) %>%
        .[
          variable %>%
            str_remove("^(d_|s_)") %>%
            paste0("att_", .) %>%
            str_remove("_\\d+$")
        ],
      latent_id = variable %>%
        str_extract("\\d+$")
    ) %>%
    select(-variable) %>%
    pivot_wider(
      names_from = type,
      values_from = c(base),
      names_glue = "{type}"
    )

  pos = write_estimates(
    wb,
    model_name,
    wb_df_measurement,
    pos,
    type = "Measurement"
  )

  saveWorkbook(
    wb,
    file.path(output_dir, paste0(model_name, "_coefs.xlsx")),
    overwrite = TRUE
  )
}

write_estimates = function(
  wb,
  model_name,
  wb_df_measurement,
  pos,
  type = "Choice"
) {
  if (wb_df_measurement %>% nrow() == 0) {
    return(pos)
  }

  writeData(
    wb,
    model_name,
    paste0(type, " submodel"),
    startCol = pos$x,
    startRow = pos$y
  )
  pos$y = pos$y + 1

  # set format before writing to prevent "number stored as text" warning
  addStyle(
    wb,
    model_name,
    createStyle(
      numFmt = "@",
      halign = "right",
      fontName = "Consolas",
      fontSize = 9.5
    ),
    rows = (pos$y + 1):(pos$y + nrow(wb_df_measurement)),
    cols = (pos$x + 1):(pos$x + ncol(wb_df_measurement) - 1),
    gridExpand = TRUE
  )

  writeData(
    wb,
    model_name,
    wb_df_measurement,
    startCol = pos$x,
    startRow = pos$y
  )

  setColWidths(
    wb,
    model_name,
    cols = pos$x:pos$x,
    widths = "auto"
  )

  # change colors according to significance
  sig_cols <- (pos$x + 1):(pos$x + ncol(wb_df_measurement) - 1)
  sig_rows <- (pos$y + 1):(pos$y + nrow(wb_df_measurement))
  cell <- 'INDIRECT(ADDRESS(ROW(),COLUMN()))'

  # Rules added in reverse priority order (last added = highest priority in Excel)
  sig_style <- function(...) {
    createStyle(fontName = "Consolas", fontSize = 9.5, ...)
  }

  # non-significant: grayed out (lowest priority) — NBSP prefix = CHAR(160)
  conditionalFormatting(
    wb,
    model_name,
    cols = sig_cols,
    rows = sig_rows,
    rule = paste0('LEFT(', cell, ',1)=CHAR(160)'),
    style = sig_style(fontColour = "#BDBDBD")
  )
  # . p < 0.2: light gray
  conditionalFormatting(
    wb,
    model_name,
    cols = sig_cols,
    rows = sig_rows,
    rule = paste0('LEFT(', cell, ',1)="."'),
    style = sig_style(fontColour = "#7fa031")
  )
  # * p < 0.1: yellow
  conditionalFormatting(
    wb,
    model_name,
    cols = sig_cols,
    rows = sig_rows,
    rule = paste0('LEFT(', cell, ',1)="*"'),
    style = sig_style(fontColour = "#7D6608", bgFill = "#FFF9C4")
  )
  # ** p < 0.05: orange
  conditionalFormatting(
    wb,
    model_name,
    cols = sig_cols,
    rows = sig_rows,
    rule = paste0('LEFT(', cell, ',2)="**"'),
    style = sig_style(fontColour = "#833C00", bgFill = "#FFE0B2")
  )
  # *** p < 0.01: dark red (highest priority)
  conditionalFormatting(
    wb,
    model_name,
    cols = sig_cols,
    rows = sig_rows,
    rule = paste0('LEFT(', cell, ',3)="***"'),
    style = sig_style(fontColour = "#7B0000", bgFill = "#FFC7CE")
  )

  return(list(x = pos$x + ncol(wb_df_measurement) + 1, y = 1))
}
