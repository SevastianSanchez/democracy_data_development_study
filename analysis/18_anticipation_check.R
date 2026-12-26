# 18 Does erosion start before its official onset year? (anticipation check for the erosion models)
# File 17 found no significant drift before onset, but dissemination (SPI P2) dips about 2.7 points two years
# before onset. If erosion of the statistical system begins before V-Dem dates the episode, the year before onset
# is already "treated" and the main estimates (file 02, reference year t-1) understate the response.
# This file re-runs the Callaway & Sant'Anna erosion models allowing 1 and 2 years of anticipation
# (did package, anticipation = 1 or 2): the reference year moves back to t-2 or t-3, and the estimates for the
# years between the reference year and onset become possible early effects instead of pre-trends.
# Outcomes: dissemination (P2), production (P4), infrastructure (P5), and the growth-minus-price gap (file 08:
# national accounts items minus the CPI base-year item).
# Because SPI starts in 2016, a reference year two or three years before onset drops the earliest onset cohorts
# (2017 with anticipation = 1; 2017 and 2018 with anticipation = 2). So each anticipation run is compared with the
# main specification (no anticipation) re-estimated on the same onset cohorts.
# Same sample, controls, comparison group and bootstrap as files 02 and 08. Main models are not changed.
# Run from analysis/:  Rscript 18_anticipation_check.R

source("../data_processing/settings.R")
source("helpers.R")
suppressPackageStartupMessages(library(did))

# Samples (identical to files 02 and 08 / 17) ---------------------------------------------
erosion_sample_rule <- function(data) {
  data %>%
    filter(year >= first_spi_year, year <= last_spi_year, in_erosion_sample) %>%
    group_by(country_code) %>%
    filter(n() == last_spi_year - first_spi_year + 1,
           all(!is.na(p2_services) & !is.na(p4_sources) & !is.na(p5_infra)),
           all(!is.na(log_gdppc))) %>%
    ungroup()
}
pillar_sample <- erosion_sample_rule(load_analysis_panel())
gap_sample <- read_csv("../data/output_datasets/spi_subindicator_panel.csv", show_col_types = FALSE) %>%
  mutate(growth_statistics = (p5_01_national_accounts_sna + p5_02_national_accounts_base) / 2,
         gap_growth_minus_price = growth_statistics - p5_04_cpi_base_year) %>%
  erosion_sample_rule() %>%
  group_by(country_code) %>%
  filter(all(!is.na(growth_statistics) & !is.na(p5_04_cpi_base_year))) %>%
  ungroup()
outcomes <- c(pillars, growth_vs_price_gap = "gap_growth_minus_price")
outcome_samples <- list(dissemination = pillar_sample, production = pillar_sample,
                        infrastructure = pillar_sample, growth_vs_price_gap = gap_sample)

# Restrict onset cohorts: countries whose onset is too early for the reference year are dropped entirely
# (they are neither treated nor clean controls in that run).
restrict_cohorts <- function(data, earliest_onset) {
  data %>%
    filter(erosion_onset_year == 0 | erosion_onset_year >= earliest_onset) %>%
    mutate(country_id = as.integer(factor(country_code)))
}

fit_with_anticipation <- function(outcome, anticipation_years, earliest_onset) {
  data <- restrict_cohorts(outcome_samples[[outcome]], earliest_onset)
  set.seed(random_seed)
  group_time_effects <- att_gt(yname = outcomes[[outcome]], tname = "year", idname = "country_id",
                               gname = "erosion_onset_year", xformla = cs_controls, data = data,
                               control_group = "notyettreated", base_period = "universal",
                               anticipation = anticipation_years, bstrap = TRUE, biters = bootstrap_draws,
                               clustervars = "country_id", print_details = FALSE)
  event_study <- aggte(group_time_effects, type = "dynamic", min_e = cs_min_event_time, max_e = cs_max_event_time,
                       bstrap = TRUE, biters = bootstrap_draws, na.rm = TRUE)
  tibble(outcome = outcome, anticipation_years = anticipation_years, earliest_onset_cohort = earliest_onset,
         countries = n_distinct(data$country_code),
         onsets = n_distinct(data$country_code[data$erosion_onset_year > 0]),
         event_time = event_study$egt, estimate = event_study$att.egt, std_error = event_study$se.egt,
         average_post_onset = event_study$overall.att, average_post_onset_se = event_study$overall.se)
}

# Runs: main spec on all cohorts (as file 02/08), and for each anticipation setting the main spec and the
# anticipation spec on the same cohorts.
runs <- tibble::tribble(
  ~comparison,                       ~anticipation_years, ~earliest_onset,
  "Main (all onsets)",               0,                   2017,
  "Main, onsets 2018 on",            0,                   2018,
  "Anticipation 1 year",             1,                   2018,
  "Main, onsets 2019 on",            0,                   2019,
  "Anticipation 2 years",            2,                   2019)

anticipation_estimates <- bind_rows(lapply(seq_len(nrow(runs)), function(i)
  bind_rows(lapply(names(outcomes), function(o)
    fit_with_anticipation(o, runs$anticipation_years[i], runs$earliest_onset[i]) %>%
      mutate(comparison = runs$comparison[i], .before = 1))))) %>%
  mutate(p_value = 2 * pnorm(-abs(estimate / std_error)),
         average_post_onset_p_value = 2 * pnorm(-abs(average_post_onset / average_post_onset_se)))
write_csv(anticipation_estimates, "../results/tables/18_anticipation_estimates.csv")

anticipation_estimates %>%
  mutate(across(c(estimate, std_error, average_post_onset, average_post_onset_se), ~round(.x, 2)),
         across(c(p_value, average_post_onset_p_value), ~round(.x, 3))) %>%
  select(comparison, outcome, onsets, event_time, estimate, std_error, p_value,
         average_post_onset, average_post_onset_se, average_post_onset_p_value) %>%
  print(n = Inf, width = Inf)
