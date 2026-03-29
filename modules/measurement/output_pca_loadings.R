output_pca_loadings <- function(output_dir) {
  wb <- createWorkbook()

  file_path = file.path(
    output_dir,
    "factor",
    paste0(CONFIG$ICLV_SPECS$factor_analysis$nfactors, "_loadings.csv")
  )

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

  addWorksheet(wb, "loadings")
  df <- read_csv(file_path)
  writeData(wb, "loadings", df)

  setColWidths(wb, "loadings", cols = 1:ncol(df), widths = "auto")

  addStyle(
    wb,
    "loadings",
    style = num_style,
    cols = 3:(ncol(df) - 1),
    rows = 2:(nrow(df) + 1),
    gridExpand = TRUE
  )

  addStyle(
    wb,
    "loadings",
    style = normal_style,
    cols = 3:(ncol(df) - 1),
    rows = 2:(nrow(df) - 2),
    gridExpand = TRUE
  )

  conditionalFormatting(
    wb,
    "loadings",
    cols = 3:(ncol(df) - 1),
    rows = 2:(nrow(df) - 2),
    rule = "ABS(C2) >= 0.3",
    style = highlight_weak_style
  )

  conditionalFormatting(
    wb,
    "loadings",
    cols = 3:(ncol(df) - 1),
    rows = 2:(nrow(df) - 2),
    rule = sprintf(
      "AND(C2 != \"\", ABS(C2) = MAX(ABS($C2:$%s2)))",
      int2col(ncol(df) - 1)
    ),
    style = highlight_strong_style
  )

  saveWorkbook(
    wb,
    file = file.path(
      output_dir,
      "factor",
      paste0(CONFIG$ICLV_SPECS$factor_analysis$nfactors, "_loadings.xlsx")
    ),
    overwrite = TRUE
  )
}
