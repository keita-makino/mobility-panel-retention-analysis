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

DATA$data_2021 %>%
  mutate(
    iv_commute_frequency = pmax(
      c07a_work_location_primary_2021,
      0
    )
  ) %>%
  select(iv_commute_frequency) %>%
  table(useNA = "ifany")

database %>%
  select(iv_commute_frequency)

main(overwrite_data = FALSE)

data_ca %>%
  select(meta_distribution_channel) %>%
  table(useNA = "ifany")

database %>%
  select(eng_transport_mention) %>%
  table(useNA = "ifany")

database %>%
  filter(eng_comment == 2) %>%
  select(eng_survey_sentiment) %>%
  # create histogram of eng_survey_sentiment
  ggplot(aes(x = eng_survey_sentiment)) +
  geom_histogram(
    binwidth = 0.1,
    boundary = 0
  ) +
  theme_bw() +
  labs(
    x = "Survey Sentiment Score",
    y = "Count"
  )

ggsave(
  "dist/llm/eng_survey_sentiment_histogram.png",
  width = 8,
  height = 4
)

c(
  "iv_age",
  "iv_gender",
  "iv_education",
  "iv_children"
) %>%
  map(
    ~ database %>%
      select(all_of(.x), dv_retention) %>%
      group_by_all() %>%
      summarise(count = n()) %>%
      ungroup() %>%
      group_by(!!sym(.x)) %>%
      mutate(percent = count / sum(count) * 100) %>%
      select(-count) %>%
      pivot_wider(
        names_from = dv_retention,
        values_from = c(percent),
        names_glue = "{.value}_dv{dv_retention}"
      )
  )

database %>%
  select(iv_income, dv_retention) %>%
  mutate(bin = floor(iv_income / 0.5) * 0.5) %>%
  count(dv_retention, bin) %>%
  group_by(dv_retention) %>%
  mutate(share = n / sum(n)) %>%
  ggplot(aes(x = bin, y = share, fill = factor(dv_retention))) +
  ggplot2::geom_col(position = "dodge", width = 0.4) +
  theme_bw() +
  labs(
    x = "Log Income-to-Rent Ratio (binned)",
    y = "Share",
    fill = "Attrition (Red)\nRetention (Blue)"
  )

ggsave(
  "dist/descriptive/income_retention_distribution.png",
  width = 8,
  height = 4
)

c(
  "iv_neighborhood",
  "iv_commute_frequency",
  "iv_remote_work_frequency",
  "iv_ldt",
  "iv_ridehailing",
  "iv_leisure_bus",
  "iv_leisure_rail",
  "iv_walk_days",
  "iv_bike_days",
  "iv_online_shopping_non_grocery",
  "iv_online_shopping_grocery"
) %>%
  map(
    ~ database %>%
      select(all_of(.x), dv_retention) %>%
      group_by_all() %>%
      summarise(count = n()) %>%
      ungroup() %>%
      group_by(!!sym(.x)) %>%
      mutate(percent = count / sum(count) * 100) %>%
      select(-count) %>%
      pivot_wider(
        names_from = dv_retention,
        values_from = c(percent),
        names_glue = "{.value}_dv{dv_retention}"
      )
  )
