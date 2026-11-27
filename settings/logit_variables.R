logit_variables <- list(
  logit_channel = list(
    label = "Recruitment channel",
    group = "channel",
    source = list(item = "recruitment_source"),
    question = "2021 recruitment channel",
    scale = "Source category",
    coding = "OP (base), convenience, mail-online"
  ),
  iv_age = list(
    label = "Age",
    group = "control",
    source = list(item = "b01_yearborn"),
    question = "Year of birth",
    scale = "Year",
    coding = "18-34, 35-54 (base), 55+"
  ),
  iv_gender = list(
    label = "Gender",
    group = "control",
    source = list(item = "b05_gender"),
    question = "Gender",
    scale = "Survey categories",
    coding = "Women (base), non-women"
  ),
  iv_education = list(
    label = "Education",
    group = "control",
    source = list(item = "b07_educational_background"),
    question = "Educational background",
    scale = "Survey categories",
    coding = "Below bachelor's, bachelor's (base), graduate"
  ),
  iv_children = list(
    label = "Children under 18 in household",
    group = "control",
    source = list(item = "d02b_hh_comp_under18"),
    question = "Household members under 18",
    scale = "Count",
    coding = "None (base), any",
    notes = "A displayed but unanswered count (-99999) counts as none, as in the ICLV (user, 2026-11-27)."
  ),
  iv_working_or_studying = list(
    label = "Working or studying",
    group = "control",
    source = list(
      study = "c01_*",
      work = "c02_*"
    ),
    question = "Working or studying",
    scale = "Work and study checkboxes",
    coding = "Neither (base), either, missing",
    notes = "Only known workers/students can activate commute and remote-work dummies."
  ),
  logit_income = list(
    label = "Income relative to rent (log)",
    group = "control",
    source = list(
      income = "b08_hh_income",
      rent = "ZIP rent lookup"
    ),
    question = "Household income",
    scale = "Income bands and monthly rent",
    coding = "Log of income-band midpoint divided by annual rent; missing set to 0 with a 0/1 missing dummy",
    notes = paste(
      "The models add logit_income_missing for a missing income band (committee, 2026-11-26).",
      "A California ZIP without a rent takes the median ZIP rent of the logit population (user, 2026-11-27)."
    )
  ),
  iv_neighborhood = list(
    label = "Neighborhood type",
    group = "control",
    source = list(item = "d03_neighborhood_type"),
    question = "Neighborhood type",
    scale = "Survey categories",
    coding = "Urban (base), suburban, town or rural"
  ),
  logit_weekly_vmt = list(
    label = "Weekly vehicle miles",
    group = "V",
    source = list(
      miles = "e06_weekly_vmt_ml",
      kilometers = "e06_weekly_vmt_km"
    ),
    question = "Vehicle distance per week",
    scale = "Miles or kilometers per week",
    coding = "None, positive tertiles of logit_vmt_weekly_adj, missing",
    notes = paste(
      "Proposed: use miles when available, otherwise convert kilometers.",
      "logit_vmt_weekly_adj treats 5,000+ miles as annual and divides by 52; still above 2,000 is missing;",
      "2,000-5,000 stays as reported (committee, 2026-11-26). logit_vmt_weekly_flag marks both.",
      "Cut points use positive adjusted values among eligible first-timers."
    )
  ),
  logit_commute_frequency = list(
    label = "Commute frequency",
    group = "V",
    source = list(item = "c07a_work_location_primary_2021"),
    question = "Frequency at primary work or school location",
    scale = "Days per week bands",
    coding = "Among workers/students: less than weekly (base), 1-2, 3+, missing"
  ),
  logit_commute_distance = list(
    label = "Commute distance",
    group = "V",
    source = list(
      miles = "e02_distance_work_school_from_home_ml",
      kilometers = "e02_distance_work_school_from_home_km"
    ),
    question = "Home-to-work or school distance",
    scale = "Miles or kilometers",
    coding = "Among workers/students: lowest tertile (base), middle, top, missing",
    notes = "Distance proxies travel time. Use eligible workers/students for cut points. Confirm unit precedence."
  ),
  logit_monthly_modes = list(
    label = "Modes used monthly",
    group = "S",
    source = list(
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
      public_bus = c("e04d_work_freq_public_bus_2021", "e05d_leisure_freq_public_bus_2021"),
      rail = c("e04e_work_freq_rail_train_2021", "e05e_leisure_freq_rail_train_2021"),
      ridehailing = c("e04f_work_freq_ridehailing_2021", "e05f_leisure_freq_ridehailing_2021"),
      personal_bike_scooter = c(
        "e04g_work_freq_personal_bike_scooter_2021",
        "e05g_leisure_freq_personal_bike_scooter_2021"
      ),
      shared_bike_scooter = c(
        "e04h_work_freq_shared_bike_scooter_2021",
        "e05h_leisure_freq_shared_bike_scooter_2021"
      ),
      walking = c("e04i_work_freq_walk_2021", "e05i_leisure_freq_walk_2021")
    ),
    question = "Modes used at least monthly",
    scale = "Count of distinct modes",
    coding = "0-1, 2, 3+, missing",
    notes = paste(
      "Count the ten named modes once each if used at least monthly in either frequency grid.",
      "A blank item counts as not used unless every commute and leisure item is blank, which gives missing",
      "(committee, 2026-11-26). The unspecified Other item and recency items are excluded."
    )
  ),
  logit_transit = list(
    label = "Leisure bus or rail use",
    group = "S",
    source = list(
      bus = "e05d_leisure_freq_public_bus_2021",
      rail = "e05e_leisure_freq_rail_train_2021"
    ),
    question = "Leisure bus or rail frequency",
    scale = "Frequency categories",
    coding = "Less than monthly (base), not available, monthly, weekly or more, missing",
    notes = "The higher frequency of bus and rail measures transit use without double-counting trips."
  ),
  logit_ridehailing = list(
    label = "Ridehailing use",
    group = "S",
    source = list(
      item = "e07b_freq_ridehailing",
      grid = c("e07a_freq_carsharing", "e07b_freq_ridehailing", "e07c_freq_nikesharing", "e07d_freq_share_escooter")
    ),
    question = "How recently used ridehailing",
    scale = "Recency categories",
    coding = "Never, before last 30 days, last 30 days, missing",
    notes = "A blank row counts as never used if any row of Q7 is answered; an all-blank Q7 is missing (committee, 2026-11-26)."
  ),
  logit_shared_mobility = list(
    label = "Bikeshare or shared scooter use",
    group = "S",
    source = list(
      bike = "e07c_freq_nikesharing",
      scooter = "e07d_freq_share_escooter",
      grid = c("e07a_freq_carsharing", "e07b_freq_ridehailing", "e07c_freq_nikesharing", "e07d_freq_share_escooter")
    ),
    question = "How recently used bikeshare or shared scooter",
    scale = "Recency categories",
    coding = "Never, before last 30 days, last 30 days, missing",
    notes = paste(
      "Use the most recent use of either service. Pool ever-use if under 5% of eligible first-timers used either in the last 30 days.",
      "A blank row counts as never used if any row of Q7 is answered; an all-blank Q7 is missing (committee, 2026-11-26)."
    )
  ),
  logit_remote_work = list(
    label = "Working or studying at home",
    group = "O",
    source = list(item = "c07c_work_location_home_2021"),
    question = "Frequency of working or studying at home",
    scale = "Days per week bands",
    coding = "Among workers/students: less than weekly (base), 1-2, 3+, missing"
  ),
  logit_shopping = list(
    label = "Monthly online orders",
    group = "O",
    source = list(
      non_grocery_home = "f01a_freq_online_non_grocery_home_2021",
      non_grocery_curbside = "f01b_freq_online_non_grocery_curbside_2021",
      non_grocery_locker = "f01c_freq_online_non_grocery_locker_2021",
      grocery_home = "f01f_freq_online_grocery_home_2021",
      grocery_curbside = "f01g_freq_online_grocery_curbside_2021"
    ),
    question = "Monthly online orders for goods",
    scale = "Sum of five monthly counts",
    coding = "None, tertiles of positive totals, missing",
    notes = "Covers grocery and non-grocery delivery and pickup. All blank or any invalid gives missing. Other blanks contribute zero."
  ),
  logit_walking = list(
    label = "Leisure walking days",
    group = "O",
    source = list(
      item = "e15b_walk_exercise_days_week",
      grid = c("e15a_walk_places_days_week", "e15b_walk_exercise_days_week",
               "e15c_bike_places_days_week", "e15d_bike_exercise_days_week")
    ),
    question = "Days walking for leisure or exercise",
    scale = "Days per week",
    coding = "None, 1-2 days, 3+ days, missing",
    notes = "The Q15 grid is used only for the blank-row check in the inventory; the coding is unchanged (committee, 2026-11-26)."
  ),
  logit_bicycling = list(
    label = "Leisure bicycling days",
    group = "O",
    source = list(
      item = "e15d_bike_exercise_days_week",
      grid = c("e15a_walk_places_days_week", "e15b_walk_exercise_days_week",
               "e15c_bike_places_days_week", "e15d_bike_exercise_days_week")
    ),
    question = "Days bicycling for leisure or exercise",
    scale = "Days per week",
    coding = "None, 1-2 days, 3+ days, missing",
    notes = "The Q15 grid is used only for the blank-row check in the inventory; the coding is unchanged (committee, 2026-11-26)."
  ),
  iv_ldt = list(
    group = "excluded",
    source = list(item = "e11a_ldt_leisure_*"),
    question = "Out-of-town leisure trips",
    scale = "Trip counts",
    coding = "Omit from the proposed specification",
    notes = "Committee recommended omission."
  ),
  D1 = list(
    group = "disposition",
    source = list(opinion = "EN01_OP_1", convenience_and_mail_online = "EN01_MO_CV_1_2"),
    question = "Provided an email address",
    scale = "Yes/no",
    coding = "Nonblank email",
    notes = "Uses the channel SAVs before ZIP filtering. An unmatched or conflicting ID has unknown email status."
  ),
  D2 = list(
    group = "disposition",
    source = list(item = "en02_future_recruitment_dv"),
    question = "Declined future contact",
    scale = "Checkbox",
    coding = "Code 1 is opt-out. Applicable to non-OP respondents who provided email.",
    notes = "Confirm whether missing means unchecked."
  ),
  C = list(
    group = "outcome",
    source = list(
      email = "D1",
      opt_out = "D2"
    ),
    question = "Consented to recontact",
    scale = "Yes/no",
    coding = "Provided email and did not opt out where asked"
  ),
  D3 = list(
    group = "disposition",
    source = list(item = "Invitation records"),
    question = "Was invited in 2023",
    scale = "Yes/no",
    coding = "Compare invitation with C where observed",
    notes = "Record source pending."
  ),
  D4 = list(
    group = "disposition",
    source = list(item = "Delivery records"),
    question = "Invitation bounced",
    scale = "Yes/no",
    coding = "Among consenters where records exist",
    notes = "Record source pending."
  ),
  D5 = list(
    group = "disposition",
    source = list(item = "2023 export status flags"),
    question = "Started the 2023 survey",
    scale = "Yes/no",
    coding = "Among consenters where start status is observed",
    notes = "Confirm 2023 export coverage and definition."
  ),
  R = list(
    group = "outcome",
    source = list(item = "2023 classification"),
    question = "Reached designated item and passed screens",
    scale = "Yes/no",
    coding = "Among consenters. R_all uses zero for known non-consenters.",
    notes = "Confirm item and quality screen rules."
  )
)
