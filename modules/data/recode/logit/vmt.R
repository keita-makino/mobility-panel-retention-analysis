# Some weekly VMT entries look like annual mileage. Applied to miles after any
# kilometer conversion: 5,000 or more is treated as annual and divided by 52,
# and a result still above 2,000 becomes missing; values above 2,000 and below
# 5,000 are ambiguous and kept as reported.
adjust_weekly_vmt <- function(miles) {
  annual <- !is.na(miles) & miles >= 5000
  value <- ifelse(annual, miles / 52, miles)
  too_large <- annual & value > 2000
  value[too_large] <- NA_real_
  ambiguous <- !is.na(miles) & miles > 2000 & miles < 5000

  flag <- case_when(
    too_large ~ 3,
    annual ~ 1,
    ambiguous ~ 2,
    !is.na(miles) ~ 0
  ) %>%
    labelled(
      labels = c(
        "Not adjusted" = 0,
        "Annual, divided by 52" = 1,
        "Ambiguous (2,000-5,000), kept" = 2,
        "Annual, still above 2,000 after dividing; set to missing" = 3
      )
    )

  return(list(value = value, flag = flag))
}

recode_logit_vmt <- function(df) {
  print("Recoding logit weekly VMT variable")

  vmt <- adjust_weekly_vmt(
    convert_distance_to_miles(
      parse_typed_number(df$e06_weekly_vmt_ml, item = "vmt")$value,
      parse_typed_number(df$e06_weekly_vmt_km, item = "vmt")$value
    )
  )
  # Tertile cut points among positive values of eligible first-timers.
  vmt_breaks <- get_tertile_breaks(vmt$value[df$eligible_logit %in% TRUE & vmt$value > 0])

  df_recoded <- df %>%
    mutate(
      logit_vmt_weekly_adj = vmt$value,
      logit_vmt_weekly_flag = vmt$flag,
      logit_weekly_vmt = case_when(
        logit_vmt_weekly_adj == 0 ~ 1,
        logit_vmt_weekly_adj <= vmt_breaks[1] ~ 2,
        logit_vmt_weekly_adj <= vmt_breaks[2] ~ 3,
        logit_vmt_weekly_adj > vmt_breaks[2] ~ 4,
        TRUE ~ 5
      ) %>%
        labelled(
          labels = c(
            "none" = 1,
            "tertile_1" = 2,
            "tertile_2" = 3,
            "tertile_3" = 4,
            "missing" = 5
          ),
          label = paste(
            "Positive adjusted weekly VMT cut points (miles):",
            paste(format(vmt_breaks, digits = 12), collapse = ", ")
          )
        )
    )

  return(df_recoded)
}
