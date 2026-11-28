# The ten named modes of the commute (E4) and leisure (E5) frequency grids.
# The unspecified Other item and the recency items are excluded.
LOGIT_MONTHLY_MODE_ITEMS <- list(
  drive_alone = c(
    "e04a_work_freq_private_vehicle_alone_2021",
    "e05a_leisure_freq_private_vehicle_alone_2021"
  ),
  carpool = c(
    "e04b_work_freq_private_vehicle_pool_2021",
    "e05b_leisure_freq_private_vehicle_pool_2021"
  ),
  school_bus = "e04c_work_freq_school_bus_2021",
  carsharing = "e05c_leisure_carshare_2021",
  public_bus = c(
    "e04d_work_freq_public_bus_2021",
    "e05d_leisure_freq_public_bus_2021"
  ),
  rail = c(
    "e04e_work_freq_rail_train_2021",
    "e05e_leisure_freq_rail_train_2021"
  ),
  ridehailing = c(
    "e04f_work_freq_ridehailing_2021",
    "e05f_leisure_freq_ridehailing_2021"
  ),
  personal_bike_scooter = c(
    "e04g_work_freq_personal_bike_scooter_2021",
    "e05g_leisure_freq_personal_bike_scooter_2021"
  ),
  shared_bike_scooter = c(
    "e04h_work_freq_shared_bike_scooter_2021",
    "e05h_leisure_freq_shared_bike_scooter_2021"
  ),
  walking = c(
    "e04i_work_freq_walk_2021",
    "e05i_leisure_freq_walk_2021"
  )
)

# Number of modes with at least one item used monthly. `monthly_use` holds
# one logical column per item.
count_monthly_modes <- function(monthly_use, modes = LOGIT_MONTHLY_MODE_ITEMS) {
  used <- lapply(modes, function(items) Reduce(`|`, monthly_use[items]))

  return(rowSums(as.data.frame(used)))
}

recode_logit_modes <- function(df) {
  print("Recoding logit monthly modes variable")

  items <- unique(unlist(LOGIT_MONTHLY_MODE_ITEMS, use.names = FALSE))
  # Used at least monthly: codes 3 to 6 of the frequency grids.
  monthly_use <- df %>%
    ungroup() %>%
    transmute(
      across(
        all_of(items),
        ~ case_when(
          .x %in% 3:6 ~ TRUE,
          .x %in% 0:2 ~ FALSE,
          TRUE ~ NA
        )
      )
    )
  # A blank item counts as not used, unless every commute and leisure item
  # is blank; then the count is missing (committee rule). This also covers
  # the commute grid that nonworkers and nonstudents did not see.
  all_blank <- rowSums(!is.na(monthly_use)) == 0
  n_modes <- monthly_use %>%
    mutate(across(everything(), ~ coalesce(.x, FALSE))) %>%
    count_monthly_modes()
  n_modes[all_blank] <- NA

  df_recoded <- df %>%
    mutate(
      logit_monthly_modes = case_when(
        n_modes %in% 0:1 ~ 1,
        n_modes == 2 ~ 2,
        n_modes >= 3 ~ 3,
        TRUE ~ 4
      ) %>%
        labelled(
          labels = c(
            "0_to_1" = 1,
            "2" = 2,
            "3_plus" = 3,
            "missing" = 4
          )
        )
    )

  return(df_recoded)
}
