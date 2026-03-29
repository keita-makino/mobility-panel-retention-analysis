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
          )
      ) {
        source(.x)
      }
    }
  )
