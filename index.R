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
library(polycor)

load_dot_env()

# options(error = function() {
#   traceback(2)
#   browser()
# })

options(error = NULL)

# Source modules (defines functions)
source("modules/index.R")

CONFIG <- get_config()
assign("CONFIG", CONFIG, envir = globalenv())

main = function(overwrite_data = FALSE) {
  if (!file.exists("dist/data/database.sav") | overwrite_data) {
    DATA <- load_data()
    assign("DATA", DATA, envir = globalenv())
    database <- create_database()
  } else {
    database <- read_sav("dist/data/database.sav")
  }
  database = database %>%
    filter(dv_retention != 1) %>%
    mutate(dv_retention = dv_retention - 1)

  assign("database", database, envir = globalenv())

  # apollo(database, output_only = TRUE, use_latest_folder = TRUE)
  iclv(database)
}

main(overwrite_data = FALSE)
