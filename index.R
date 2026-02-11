rm(list = ls())

library(tidyverse)
library(haven)
library(apollo)
library(zipcodeR)
library(patchwork)
library(openxlsx)
library(dotenv)

load_dot_env()

# Source modules (defines functions)
source("modules/index.R")

CONFIG <- get_config()
DATA <- load_data()

main <- function(overwrite_data = FALSE) {
  if (!file.exists("dist/database.sav") | overwrite_data) {
    create_database()
  }

  database <- read_sav("dist/database.sav")
}

main(overwrite_data = TRUE)
