base_path <- whereami::thisfile() %>% dirname()

filenames <- list.files(
  base_path,
  pattern = "\\.R$",
  full.names = TRUE,
  recursive = TRUE
)

filenames %>%
  walk(
    ~ {
      if (
        !.x %in%
          c(
            file.path(base_path, "index.R")
          ) &&
          basename(.x) != "iclv.R" &&
          basename(.x) != "mnl.R" &&
          basename(.x) != "logit.R" &&
          basename(.x) != "status_table.R" &&
          basename(.x) != "flow_table.R" &&
          basename(.x) != "longitudinal_tables.R" &&
          basename(.x) != "deliverable.R"
      ) {
        source(.x)
      }
    }
  )
