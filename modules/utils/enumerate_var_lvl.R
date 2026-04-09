enumerate_var_lvl <- function(var) {
  if (var$type %in% c("categorical", "ordinal")) {
    levels <- names(var$levels)
    setdiff(levels, as.character(var$base))
  } else {
    NA_character_
  }
}
