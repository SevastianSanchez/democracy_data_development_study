# Builds the one dataset used by every file in analysis/.
# Input : data/output_datasets/merged_full_NEW.csv (all countries, 2004-2023, before any SDG-based filtering)
# Output: data/output_datasets/analysis_panel.csv
# Run from the repository root:  Rscript data_processing/build_analysis_panel.R

suppressPackageStartupMessages({library(dplyr); library(readr); library(tidyr)})
source("data_processing/settings.R")

# Sample rule (2026-12-04): keep every country with at least one SPI pillar score (Pillar 2, 4 or 5) in
# 2016-2023. The old merged_exclusive.csv also required SDG Index coverage and 70% coverage of the overall
# SPI score (which needs Pillar 3); neither is used by the new framing, so those rules dropped countries
# for no reason (Libya, West Bank and Gaza, Timor-Leste, Central African Republic, Equatorial Guinea).
# Each model then keeps the country-years it has data for (democracy score, controls, pillar).
merged_all_countries <- read_csv("data/output_datasets/merged_full_NEW.csv", show_col_types = FALSE)
countries_with_spi_pillars <- merged_all_countries %>%
  filter(year >= first_spi_year, year <= last_spi_year,
         !is.na(p2_services) | !is.na(p4_sources) | !is.na(p5_infra)) %>%
  distinct(country_code) %>% pull()
merged <- merged_all_countries %>% filter(country_code %in% countries_with_spi_pillars)

# 1. Democracy levels -----------------------------------------------------------
# EIU = di_score (baseline). V-Dem Polyarchy = elect_dem_ert, the version in ert.csv,
# so the 3-year changes and the erosion episodes come from the same V-Dem release.
democracy <- merged %>%
  transmute(country_code, year,
            eiu_score       = di_score,
            polyarchy_score = elect_dem_ert * polyarchy_rescale)

# 2. 3-year changes (t-3 to t), matched by year, not by row ----------------------
# Computed on all years 2004-2023, so 2016-2018 keep their earlier years.
three_years_earlier <- democracy %>%
  transmute(country_code, year = year + 3,
            eiu_score_3yrs_earlier = eiu_score,
            polyarchy_score_3yrs_earlier = polyarchy_score)

split_change <- function(change, threshold) {
  tibble(rise = ifelse(!is.na(change) & change >=  threshold & change > 0, change, ifelse(is.na(change), NA, 0)),
         fall = ifelse(!is.na(change) & change <= -threshold & change < 0, -change, ifelse(is.na(change), NA, 0)))
}

democracy <- democracy %>%
  left_join(three_years_earlier, by = c("country_code", "year")) %>%
  mutate(eiu_change_3yr       = eiu_score - eiu_score_3yrs_earlier,
         polyarchy_change_3yr = polyarchy_score - polyarchy_score_3yrs_earlier)

eiu_split  <- split_change(democracy$eiu_change_3yr, rise_fall_threshold_eiu)
poly_split <- split_change(democracy$polyarchy_change_3yr, rise_fall_threshold_polyarchy)
democracy <- democracy %>%
  mutate(eiu_rise_3yr = eiu_split$rise, eiu_fall_3yr = eiu_split$fall,
         polyarchy_rise_3yr = poly_split$rise, polyarchy_fall_3yr = poly_split$fall)
# Falls are coded as the SIZE of the fall (a positive number), so each coefficient reads:
# rises: change in the SPI pillar per 1-point RISE in democracy;
# falls: change in the SPI pillar per 1-point FALL in democracy.
# A positive coefficient on falls means the pillar goes UP when democracy falls.

# 3. Erosion onsets (V-Dem ERT autocratization episodes) --------------------------
episodes <- merged %>%
  filter(aut_ep == 1) %>%
  distinct(country_code, aut_ep_start_yr, aut_ep_end_yr)

already_eroding <- merged %>%
  filter(year == first_spi_year, aut_ep == 1, aut_ep_start_yr <= first_spi_year) %>%
  distinct(country_code) %>% pull()

onsets <- episodes %>%
  filter(aut_ep_start_yr > first_spi_year, aut_ep_start_yr <= last_spi_year) %>%
  group_by(country_code) %>%
  summarise(erosion_onset_year = min(aut_ep_start_yr), .groups = "drop")

# Countries with V-Dem coverage in every SPI year: without it a country's erosion status is unknown,
# so it cannot serve as a "not yet eroding" comparison country.
countries_with_vdem <- merged %>%
  filter(year >= first_spi_year, year <= last_spi_year) %>%
  group_by(country_code) %>%
  filter(n() == last_spi_year - first_spi_year + 1, all(!is.na(elect_dem_ert))) %>%
  distinct(country_code) %>% pull()

# 4. Time-varying controls ----------------------------------------------------------
# Armed conflict: 1 if the country's government is a primary party to a UCDP/PRIO armed conflict
# (25+ battle deaths) that year (data/input_data/ucdp_armed_conflict_country_year.csv, built from the
# UCDP/PRIO Armed Conflict Dataset copy in the peacesciencer R package, 1946-2024).
conflict <- read_csv("data/input_data/ucdp_armed_conflict_country_year.csv", show_col_types = FALSE) %>%
  select(country_code, year, armed_conflict)
# Population is missing for 2023 in merged_exclusive.csv; 2023 gets the 2022 value (same for GDP if missing).
# Only the Callaway & Sant'Anna sample needs it (to keep the panel balanced); local projections use t-3 values.
controls <- merged %>% select(country_code, year, log_gdppc, log_pop) %>%
  group_by(country_code) %>% arrange(year) %>%
  mutate(log_pop = ifelse(year == 2023 & is.na(log_pop), lag(log_pop), log_pop),
         log_gdppc = ifelse(year == 2023 & is.na(log_gdppc), lag(log_gdppc), log_gdppc)) %>% ungroup() %>%
  left_join(conflict, by = c("country_code", "year")) %>%
  mutate(armed_conflict = ifelse(is.na(armed_conflict), 0L, armed_conflict))
controls_t3 <- controls %>% transmute(country_code, year = year + 3, log_gdppc_t3 = log_gdppc,
                                      log_pop_t3 = log_pop, armed_conflict_t3 = armed_conflict)

# 5. Assemble -------------------------------------------------------------------
analysis_panel <- merged %>%
  select(country_name, country_code, year, income_level,
         spi_comp, p2_services, p4_sources, p5_infra) %>%
  left_join(controls, by = c("country_code", "year")) %>%
  left_join(controls_t3, by = c("country_code", "year")) %>%
  left_join(democracy, by = c("country_code", "year")) %>%
  left_join(onsets, by = "country_code") %>%
  mutate(already_eroding_in_2016 = country_code %in% already_eroding,
         # did package format: onset year, 0 = no onset in 2017-2023
         erosion_onset_year = ifelse(is.na(erosion_onset_year), 0, erosion_onset_year),
         in_erosion_sample  = (!already_eroding_in_2016 | keep_already_eroding_as_controls) &
                              country_code %in% countries_with_vdem,
         erosion_onset_year = ifelse(already_eroding_in_2016, 0, erosion_onset_year)) %>%
  arrange(country_code, year)

# 6. Checks (stop the run if something is off) ------------------------------------
stopifnot(
  nrow(analysis_panel) == nrow(merged),                                   # joins added/dropped no rows
  !any(duplicated(analysis_panel[c("country_code", "year")])),
  all(analysis_panel$eiu_score >= 0 & analysis_panel$eiu_score <= 10, na.rm = TRUE),
  all(analysis_panel$polyarchy_score >= 0 & analysis_panel$polyarchy_score <= 10, na.rm = TRUE),
  all(with(analysis_panel, abs(eiu_rise_3yr - eiu_fall_3yr - eiu_change_3yr) < 1e-9 |
             is.na(eiu_change_3yr) | rise_fall_threshold_eiu > 0)),
  all(analysis_panel$erosion_onset_year %in% c(0, (first_spi_year + 1):last_spi_year))
)

write_csv(analysis_panel, "data/output_datasets/analysis_panel.csv")
message("analysis_panel.csv: ", n_distinct(analysis_panel$country_code), " countries, ",
        nrow(analysis_panel), " rows; ", sum(tapply(analysis_panel$erosion_onset_year,
        analysis_panel$country_code, max) > 0), " erosion onsets 2017-2023; ",
        length(already_eroding), " countries already eroding in 2016")
