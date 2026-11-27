# Builds the one dataset used by every file in analysis/.
# Input : data/output_datasets/merged_exclusive.csv (the same file Comp2_panel_wrangling.R reads)
# Output: data/output_datasets/analysis_panel.csv
# Run from the repository root:  Rscript data_processing/build_analysis_panel.R

suppressPackageStartupMessages({library(dplyr); library(readr); library(tidyr)})
source("data_processing/settings.R")

merged <- read_csv("data/output_datasets/merged_exclusive.csv", show_col_types = FALSE)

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
         fall = ifelse(!is.na(change) & change <= -threshold & change < 0, change, ifelse(is.na(change), NA, 0)))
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
# Falls are kept NEGATIVE, so every coefficient reads the same way:
# "change in the SPI pillar per one-point change in democracy".
# A positive coefficient on the fall means falls in democracy go with falls in the pillar.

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

# 4. Assemble -------------------------------------------------------------------
analysis_panel <- merged %>%
  select(country_name, country_code, year, income_level, log_gdppc,
         spi_comp, p2_services, p4_sources, p5_infra) %>%
  left_join(democracy, by = c("country_code", "year")) %>%
  left_join(onsets, by = "country_code") %>%
  mutate(already_eroding_in_2016 = country_code %in% already_eroding,
         # did package format: onset year, 0 = no onset in 2017-2023
         erosion_onset_year = ifelse(is.na(erosion_onset_year), 0, erosion_onset_year),
         in_erosion_sample  = !already_eroding_in_2016 | keep_already_eroding_as_controls,
         erosion_onset_year = ifelse(already_eroding_in_2016, 0, erosion_onset_year)) %>%
  arrange(country_code, year)

# 5. Checks (stop the run if something is off) ------------------------------------
stopifnot(
  nrow(analysis_panel) == nrow(merged),                                   # joins added/dropped no rows
  !any(duplicated(analysis_panel[c("country_code", "year")])),
  all(analysis_panel$eiu_score >= 0 & analysis_panel$eiu_score <= 10, na.rm = TRUE),
  all(analysis_panel$polyarchy_score >= 0 & analysis_panel$polyarchy_score <= 10, na.rm = TRUE),
  all(with(analysis_panel, abs(eiu_rise_3yr + eiu_fall_3yr - eiu_change_3yr) < 1e-9 |
             is.na(eiu_change_3yr) | rise_fall_threshold_eiu > 0)),
  all(analysis_panel$erosion_onset_year %in% c(0, (first_spi_year + 1):last_spi_year))
)

write_csv(analysis_panel, "data/output_datasets/analysis_panel.csv")
message("analysis_panel.csv: ", n_distinct(analysis_panel$country_code), " countries, ",
        nrow(analysis_panel), " rows; ", sum(tapply(analysis_panel$erosion_onset_year,
        analysis_panel$country_code, max) > 0), " erosion onsets 2017-2023; ",
        length(already_eroding), " countries already eroding in 2016")
