enumerate_var_lvl <- function(var) {
  if (var$type %in% c("categorical", "ordered")) {
    levels <- names(var$labels)
    setdiff(levels, as.character(var$base))
  } else {
    NA_character_
  }
}
