output_factor_results <- function() {
  output_dir <- file.path("dist", "factor")

  tab_names <- list.files(output_dir, pattern = "_loadings.csv$") %>%
    str_remove("_loadings.csv$")

  wb <- createWorkbook()

  num_style <- createStyle(numFmt = "0.000")
  normal_style <- createStyle(fontColour = "#999999", numFmt = "0.000")
  highlight_weak_style <- createStyle(
    fontColour = "#6d2123",
    bgFill = "#ffe7ea",
    numFmt = "0.000"
  )
  highlight_strong_style <- createStyle(
    fontColour = "#410a0c",
    bgFill = "#ffc0c7",
    numFmt = "0.000"
  )

  tab_names %>%
    walk(
      ~ {
        file_path <- file.path(
          output_dir,
          paste0(.x, "_loadings.csv")
        )

        addWorksheet(wb, .x)
        df <- read_csv(file_path)
        writeData(wb, .x, df)

        setColWidths(wb, .x, cols = 1:ncol(df), widths = "auto")

        addStyle(
          wb,
          .x,
          style = num_style,
          cols = 3:(ncol(df) - 1),
          rows = 2:(nrow(df) + 1),
          gridExpand = TRUE
        )

        addStyle(
          wb,
          .x,
          style = normal_style,
          cols = 3:(ncol(df) - 1),
          rows = 2:(nrow(df) - 2),
          gridExpand = TRUE
        )

        conditionalFormatting(
          wb,
          .x,
          cols = 3:(ncol(df) - 1),
          rows = 2:(nrow(df) - 2),
          rule = "ABS(C2) >= 0.3",
          style = highlight_weak_style
        )

        conditionalFormatting(
          wb,
          .x,
          cols = 3:(ncol(df) - 1),
          rows = 2:(nrow(df) - 2),
          rule = sprintf(
            "AND(C2 != \"\", ABS(C2) = MAX(ABS($C2:$%s2)))",
            int2col(ncol(df) - 1)
          ),
          style = highlight_strong_style
        )
      }
    )

  saveWorkbook(
    wb,
    file = file.path(output_dir, "summary.xlsx"),
    overwrite = TRUE
  )
}
