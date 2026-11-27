logit_require_columns <- function(df, columns) {
  missing <- setdiff(columns, names(df))
  if (length(missing)) {
    stop("Missing logit columns: ", paste(missing, collapse = ", "),
         call. = FALSE)
  }
}
