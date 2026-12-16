# Builds a yearly country panel of ODIN "National accounts" and "Price indexes" category scores
# and merges it with the analysis panel (run 6 sample, no SDG filter).
#
# Input: data/input_data/odin/odin_category_scores_2016_2024.csv
#   Extracted on 2026-12-16 from the ODIN bulk download (Open Data Watch, Open Data Inventory,
#   odin.opendatawatch.com/data, "Bulk Download", files 2016.xlsx ... 2024.xlsx, sheet "<year> Scores").
#   One row per country and ODIN round; raw points as recorded by ODIN:
#     coverage  = indicator coverage + data in last 5 years + last 10 years + admin level 1 + admin level 2 (0-5)
#     openness  = machine readable + non-proprietary + download options + metadata + terms of use (0-5)
#   ODIN data are CC BY 4.0. Cite as: Open Data Watch, Open Data Inventory.
#   The 2015 round is left out (not comparable with later rounds; ODIN methodology), and so is the 2026
#   round (after the analysis window).
#
# ODIN rounds are 2016, 2017, 2018, 2020, 2022, 2024. Two ways to fill the years in between:
#   interpolated  : the in-between year is the average of the rounds either side (2019, 2021, 2023),
#                   the same rule as file 04. Main version.
#   carry_forward : the in-between year repeats the latest round so far (2019 = 2018, 2021 = 2020,
#                   2023 = 2022). Uses no information from later rounds. Robustness version.
# Every score is put on a 0-100 scale (raw points x 20). A category score is the average of its
# coverage and openness scores.
#
# Output: data/output_datasets/odin_category_panel.csv

suppressPackageStartupMessages({library(dplyr); library(readr); library(tidyr)})
source("settings.R")

odin_raw <- read_csv("../data/input_data/odin/odin_category_scores_2016_2024.csv", show_col_types = FALSE)

odin_scaled <- odin_raw %>%
  transmute(country_code, year = odin_round,
            national_accounts_coverage = national_accounts_coverage_raw * 20,
            national_accounts_openness = national_accounts_openness_raw * 20,
            price_indexes_coverage     = price_indexes_coverage_raw * 20,
            price_indexes_openness     = price_indexes_openness_raw * 20) %>%
  mutate(national_accounts_score = (national_accounts_coverage + national_accounts_openness) / 2,
         price_indexes_score     = (price_indexes_coverage + price_indexes_openness) / 2)

score_columns <- setdiff(names(odin_scaled), c("country_code", "year"))
odin_round_years <- sort(unique(odin_scaled$year))   # 2016 2017 2018 2020 2022 2024
in_between_years <- setdiff(min(odin_round_years):max(odin_round_years), odin_round_years)

yearly_grid <- expand_grid(country_code = unique(odin_scaled$country_code),
                           year = min(odin_round_years):max(odin_round_years)) %>%
  left_join(odin_scaled, by = c("country_code", "year")) %>%
  mutate(odin_round_year = year %in% odin_round_years)

fill_in_between <- function(values, years, rule) {
  out <- values
  for (y in in_between_years) {
    i <- which(years == y)
    before <- values[years == y - 1]
    after  <- values[years == y + 1]
    out[i] <- if (rule == "interpolated") (before + after) / 2 else before
  }
  out
}

# Carry-forward (_cf) and round-only (_round_only) versions are made first, from the raw rounds;
# the plain column names are then overwritten with the interpolated (main) version.
odin_panel <- yearly_grid %>%
  arrange(country_code, year) %>%
  group_by(country_code) %>%
  mutate(across(all_of(score_columns), ~ fill_in_between(.x, year, "carry_forward"), .names = "{.col}_cf"),
         across(all_of(score_columns), ~ ifelse(odin_round_year, .x, NA_real_), .names = "{.col}_round_only"),
         across(all_of(score_columns), ~ fill_in_between(.x, year, "interpolated"))) %>%
  ungroup() %>%
  mutate(gap_score         = national_accounts_score - price_indexes_score,
         gap_coverage      = national_accounts_coverage - price_indexes_coverage,
         gap_openness      = national_accounts_openness - price_indexes_openness,
         gap_score_cf      = national_accounts_score_cf - price_indexes_score_cf,
         gap_score_round_only = national_accounts_score_round_only - price_indexes_score_round_only)

analysis_panel <- read_csv("../data/output_datasets/analysis_panel.csv", show_col_types = FALSE)

merged <- analysis_panel %>%
  left_join(odin_panel, by = c("country_code", "year"))

write_csv(merged, "../data/output_datasets/odin_category_panel.csv")
cat("ODIN countries:", n_distinct(odin_raw$country_code),
    "| analysis-panel countries with any ODIN category score 2016-2023:",
    n_distinct(merged$country_code[!is.na(merged$national_accounts_score) & merged$year %in% first_spi_year:last_spi_year]), "\n")
