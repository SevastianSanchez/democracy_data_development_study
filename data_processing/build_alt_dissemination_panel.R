# Builds a long country-year panel (1980-2023) for the alternative dissemination measures.
# Inputs : data/input_data/ert.csv (V-Dem Polyarchy + ERT episodes, full history),
#          data/input_data/democracy-index-eiu.csv, data/input_data/gdppc_df_long.csv,
#          data/input_data/hrv2.csv (HRV Transparency Index, expanded version "HRV2", 1980-2015;
#            extracted from HRV2ExpandedCntriesExtracted.RData on 2026-11-05),
#          data/input_data/odin/RankingView_<year>.csv (Open Data Inventory overall score;
#            rounds 2015, 2016, 2017, 2018, 2020, 2022, as downloaded earlier into this repo).
# Output : data/output_datasets/alt_dissemination_panel.csv
# Run from the repository root.

suppressPackageStartupMessages({library(dplyr); library(readr); library(tidyr)})
source("data_processing/settings.R")

ert <- read_csv("data/input_data/ert.csv", show_col_types = FALSE) %>%
  transmute(country_code = country_text_id, year,
            polyarchy_score = v2x_polyarchy * polyarchy_rescale,
            aut_ep, aut_ep_start_year, aut_ep_end_year)

eiu <- read_csv("data/input_data/democracy-index-eiu.csv", show_col_types = FALSE) %>%
  transmute(country_code, year, eiu_score = di_score)

gdp <- read_csv("data/input_data/gdppc_df_long.csv", show_col_types = FALSE) %>%
  transmute(country_code, year, log_gdppc = log(gdp_pc))

hrv <- read_csv("data/input_data/hrv2.csv", show_col_types = FALSE) %>%
  transmute(country_code, year, hrv_score = hrv_index)

# ODIN: overall score. Rounds are yearly in 2015-2018, then every other year (2020, 2022).
# The missing in-between years (2019, 2021) are filled with the midpoint of the rounds on
# either side, only when the country has both; nothing is extended past the last round.
odin_files <- list.files("data/input_data/odin", pattern = "RankingView_\\d{4}\\.csv", full.names = TRUE)
odin <- bind_rows(lapply(odin_files, function(f) read_csv(f, show_col_types = FALSE,
                                                          col_types = cols(.default = "c")))) %>%
  transmute(country_code = `Country code`, year = as.integer(Year), odin_score = as.numeric(Overall)) %>%
  filter(!is.na(odin_score)) %>%
  complete(country_code, year = 2015:2022) %>%
  group_by(country_code) %>% arrange(year) %>%
  mutate(odin_observed = !is.na(odin_score),
         odin_score = ifelse(is.na(odin_score) & year %in% c(2019, 2021),
                             (lag(odin_score) + lead(odin_score)) / 2, odin_score)) %>%
  ungroup()

panel <- ert %>%
  filter(year >= 1975, year <= 2023) %>%
  left_join(eiu, by = c("country_code", "year")) %>%
  left_join(gdp, by = c("country_code", "year")) %>%
  left_join(hrv, by = c("country_code", "year")) %>%
  left_join(odin, by = c("country_code", "year"))

earlier <- panel %>% transmute(country_code, year = year + 3,
                               eiu_3 = eiu_score, poly_3 = polyarchy_score)
panel <- panel %>% left_join(earlier, by = c("country_code", "year")) %>%
  mutate(eiu_change_3yr = eiu_score - eiu_3,
         polyarchy_change_3yr = polyarchy_score - poly_3,
         eiu_rise_3yr = ifelse(is.na(eiu_change_3yr), NA, ifelse(eiu_change_3yr >= rise_fall_threshold_eiu & eiu_change_3yr > 0, eiu_change_3yr, 0)),
         eiu_fall_3yr = ifelse(is.na(eiu_change_3yr), NA, ifelse(eiu_change_3yr <= -rise_fall_threshold_eiu & eiu_change_3yr < 0, -eiu_change_3yr, 0)),
         polyarchy_rise_3yr = ifelse(is.na(polyarchy_change_3yr), NA, ifelse(polyarchy_change_3yr >= rise_fall_threshold_polyarchy & polyarchy_change_3yr > 0, polyarchy_change_3yr, 0)),
         polyarchy_fall_3yr = ifelse(is.na(polyarchy_change_3yr), NA, ifelse(polyarchy_change_3yr <= -rise_fall_threshold_polyarchy & polyarchy_change_3yr < 0, -polyarchy_change_3yr, 0))) %>%
  select(-eiu_3, -poly_3)

stopifnot(!any(duplicated(panel[c("country_code", "year")])))
write_csv(panel, "data/output_datasets/alt_dissemination_panel.csv")
message("alt_dissemination_panel.csv: ", n_distinct(panel$country_code), " countries; HRV ",
        n_distinct(panel$country_code[!is.na(panel$hrv_score)]), " countries; ODIN ",
        n_distinct(panel$country_code[!is.na(panel$odin_score)]), " countries")
