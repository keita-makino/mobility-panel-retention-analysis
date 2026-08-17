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
  if (!file.exists("dist/data/database.sav") | overwrite_data) {
    DATA <- load_data()
    database <- create_database()
  } else {
    database <- read_sav("dist/data/database.sav")
  }

  assign("database", database, envir = globalenv())

  # apollo(database, output_only = TRUE, use_latest_folder = TRUE)
  iclv(database)
}

main(overwrite_data = FALSE)
