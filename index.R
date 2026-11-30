rm(list = ls())

library(dotenv)
library(tidyverse)
library(haven)
library(apollo)
library(zipcodeR)
library(patchwork)
library(openxlsx)
library(psych)
library(jsonlite)
library(polycor)
library(rollama)

load_dot_env()

# options(error = function() {
#   traceback(2)
#   browser()
# })

options(error = NULL)

# Source modules (defines functions)
source("modules/index.R")

CONFIG <- get_config()

main <- function(overwrite_data = FALSE) {
  database_path <- file.path("dist", "data", "database.sav")
  database <- NULL
  if (file.exists(database_path) && !overwrite_data) {
    database <- read_sav(database_path)
  }

  # Rebuild when the cache misses a column of the current build or its logit
  # sample differs from the current eligibility rule.
  required_columns <- c(
    "eligible_iclv",
    "eligible_logit",
    "passes_2021_screen",
    "logit_first_time",
    "is_ca",
    "zip_status_2021",
    "status_2023",
    "status_2023_issue",
    "screening_reason_2023",
    "is_ca_2023",
    "logit_email_entered_2021",
    "logit_weekly_vmt",
    "logit_monthly_modes",
    "logit_commute_frequency",
    "logit_commute_distance",
    "logit_shopping",
    "logit_transit",
    "logit_shared_mobility",
    "logit_vmt_weekly_adj",
    "logit_vmt_weekly_flag",
    "logit_exclusion",
    "logit_income_missing",
    "logit_gc5_2021",
    "logit_gc_blank_2021",
    "eligible_logit_s5",
    "logit_exclusion_s5"
  )
  cache_matches_sample <- all(required_columns %in% names(database)) &&
    identical(
      as.logical(database$eligible_logit),
      with(
        database,
        get_logit_eligibility(passes_2021_screen, logit_first_time, is_ca, logit_exclusion)
      )
    )
  if (!cache_matches_sample) {
    database <- create_database(load_data())
  }

  assign("database", database, envir = globalenv())
}

main(overwrite_data = FALSE)
