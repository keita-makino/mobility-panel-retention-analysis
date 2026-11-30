# Typed numeric answers (distances, weekly miles, order counts). Returns the
# value and a status: "blank" (empty, or -99999 = displayed but unanswered),
# "numeric", "range_or_word" (a range such as "2-3" takes its midpoint; a few
# words such as "once" or "none" are mapped) or "invalid".
parse_typed_number <- function(x) {
  if (is.numeric(x)) {
    value <- as.numeric(x)
    blank <- is.na(value) | value %in% -99999
    value[blank | !is.finite(value) | value < 0] <- NA_real_
    status <- ifelse(blank, "blank", ifelse(is.na(value), "invalid", "numeric"))
    return(data.frame(value, status))
  }

  s <- tolower(trimws(as.character(x)))
  blank <- is.na(s) | s == "" | s == "-99999"
  s[blank] <- ""

  number <- "(?:[0-9]+(?:\\.[0-9]*)?|\\.[0-9]+)"
  numeric_input <- grepl(paste0("^", number, "$"), s, perl = TRUE)
  value <- rep(NA_real_, length(s))
  value[numeric_input] <- as.numeric(s[numeric_input])

  s <- chartr("\u2013\u2014", "--", enc2utf8(s))
  range_pattern <- paste0("^(", number, ")\\s*-\\s*(", number, ")$")
  ranges <- grepl(range_pattern, s, perl = TRUE)
  lo <- as.numeric(sub(range_pattern, "\\1", s[ranges], perl = TRUE))
  hi <- as.numeric(sub(range_pattern, "\\2", s[ranges], perl = TRUE))
  value[ranges] <- ifelse(lo <= hi, lo / 2 + hi / 2, NA_real_)

  words <- c(
    "once" = 1,
    "o" = 0,
    "none" = 0,
    "no" = 0,
    "2 a month" = 2,
    "<1" = 0.5,
    "&lt;1" = 0.5,
    "less than once a month" = 0.5
  )
  mapped <- s %in% names(words)
  value[mapped] <- unname(words[s[mapped]])
  value[!is.finite(value) | value < 0] <- NA_real_

  status <- rep("invalid", length(s))
  status[numeric_input & !is.na(value)] <- "numeric"
  status[(ranges | mapped) & !is.na(value)] <- "range_or_word"
  status[blank] <- "blank"

  return(data.frame(value, status))
}
