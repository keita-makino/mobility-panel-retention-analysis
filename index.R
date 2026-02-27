rm(list = ls())

library(tidyverse)
library(haven)
library(apollo)
library(zipcodeR)
library(patchwork)
library(openxlsx)
library(dotenv)
library(psych)
library(jsonlite)

load_dot_env()

options(error = function() {
  traceback(2)
  browser()
})

options(error = NULL)

# Source modules (defines functions)
source("modules/index.R")

CONFIG <- get_config()
DATA <- load_data()

main = function(overwrite_data = FALSE) {
  if (!file.exists("dist/database.sav") | overwrite_data) {
    database <- create_database()
  } else {
    database <- read_sav("dist/database.sav")
  }
  database = database %>%
    mutate(
      across(
        c(starts_with("iv_"), starts_with("dv_"), starts_with("att_")),
        as.numeric
      )
    )
  assign("database", database, envir = .GlobalEnv)

  mnl(database)
}

main(overwrite_data = TRUE)

for (name in names(database)) {
  table = table(database[[name]], useNA = "ifany")
  if (length(table) < 5) {
    print(name)
    print(table)
  }
}

database$iv_income %>% as.numeric()
