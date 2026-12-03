# Grocery and non-grocery delivery and pickup orders per month.
LOGIT_ONLINE_ORDER_ITEMS <- c(
  "f01a_freq_online_non_grocery_home_2021",
  "f01b_freq_online_non_grocery_curbside_2021",
  "f01c_freq_online_non_grocery_locker_2021",
  "f01f_freq_online_grocery_home_2021",
  "f01g_freq_online_grocery_curbside_2021"
)

# Monthly order total over the items. A grid of only -99999 entries totals zero. Other
# all-blank grids and grids with invalid entries are missing. Partial blanks
# contribute zero.
get_online_order_grid <- function(df, items = LOGIT_ONLINE_ORDER_ITEMS) {
  parsed <- lapply(df[items], parse_typed_number, item = "orders")
  values <- as.data.frame(lapply(parsed, `[[`, "value"))
  status <- as.data.frame(lapply(parsed, `[[`, "status"))
  blanks <- rowSums(status == "blank")
  all_sentinel <- Reduce(`&`, lapply(df[items], function(x) {
    trimws(as.character(x)) %in% "-99999"
  }))
  total <- rowSums(values, na.rm = TRUE)
  total[(blanks == length(parsed) & !all_sentinel) | rowSums(status == "invalid") > 0] <- NA_real_

  return(list(total = total, blanks = blanks, items = parsed))
}

recode_logit_eshopping <- function(df) {
  print("Recoding logit online shopping variable")

  order_total <- get_online_order_grid(df)$total
  # Tertile cut points among positive totals of eligible first-timers.
  order_breaks <- get_tertile_breaks(
    order_total[df$eligible_logit %in% TRUE & !is.na(order_total) & order_total > 0]
  )

  df_recoded <- df %>%
    mutate(
      logit_shopping = case_when(
        order_total == 0 ~ 1,
        order_total <= order_breaks[1] ~ 2,
        order_total <= order_breaks[2] ~ 3,
        order_total > order_breaks[2] ~ 4,
        TRUE ~ 5
      ) %>%
        labelled(
          labels = c(
            "none" = 1,
            "lower_frequency" = 2,
            "middle_frequency" = 3,
            "higher_frequency" = 4,
            "missing" = 5
          ),
          label = paste(
            "Positive monthly order total cut points:",
            paste(format(order_breaks, digits = 12), collapse = ", ")
          )
        )
    )

  return(df_recoded)
}
