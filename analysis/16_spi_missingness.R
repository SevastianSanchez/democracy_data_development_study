# 16 Do countries drop out of the SPI data after democratic erosion begins? (SAMPLE concern, Rev A #11)
# If eroding countries stop reporting, their missing years would hide declines and bias the estimates
# toward zero. This file checks that, for each SPI pillar studied (dissemination P2, production P4,
# infrastructure P5), in three ways:
#   1. Share of country-years with a missing pillar score: never-eroding countries, eroding countries
#      before onset, and eroding countries from the onset year on. Same countries as the
#      Callaway & Sant'Anna models (file 02) BEFORE their complete-data filter: V-Dem coverage in every
#      SPI year, countries already eroding in 2016 left out, erosion onset = first V-Dem ERT episode
#      start in 2017-2023.
#   2. Share of countries that file 02 drops because a pillar score (or GDP) is missing in some year,
#      eroding vs never-eroding countries.
#   3. Linear probability models: missing pillar score (1/0) on "after erosion onset" (1 from the onset
#      year on), and on the EIU 3-year rise and fall (the local projection regressors), each with country
#      and year fixed effects and country-clustered standard errors.
# Run from analysis/:  Rscript 16_spi_missingness.R

source("../data_processing/settings.R")
source("helpers.R")
suppressPackageStartupMessages(library(sandwich))
panel <- load_analysis_panel()

spi_years_panel <- panel %>%
  filter(year >= first_spi_year, year <= last_spi_year) %>%
  mutate(missing_dissemination  = as.integer(is.na(p2_services)),
         missing_production     = as.integer(is.na(p4_sources)),
         missing_infrastructure = as.integer(is.na(p5_infra)),
         missing_any_pillar     = as.integer(missing_dissemination | missing_production | missing_infrastructure))
missing_outcomes <- c("missing_dissemination", "missing_production", "missing_infrastructure", "missing_any_pillar")

# 1. Shares of missing country-years ---------------------------------------------
erosion_universe <- spi_years_panel %>%
  filter(in_erosion_sample) %>%
  mutate(eroding_country = erosion_onset_year > 0,
         after_erosion_onset = as.integer(eroding_country & year >= erosion_onset_year),
         erosion_group = case_when(!eroding_country ~ "Never eroding (2017-2023)",
                                   after_erosion_onset == 1 ~ "Eroding, onset year and after",
                                   TRUE ~ "Eroding, before onset"))

missing_shares <- erosion_universe %>%
  group_by(erosion_group) %>%
  summarise(countries = n_distinct(country_code), country_years = n(),
            across(all_of(missing_outcomes), list(count = sum, share = mean)), .groups = "drop")
write_csv(missing_shares, "../results/tables/16_spi_missing_shares.csv")
print(missing_shares, width = Inf)

# 2. Countries dropped from the Callaway & Sant'Anna sample (file 02's complete-data rule) ---
countries_dropped <- erosion_universe %>%
  group_by(country_code, eroding_country) %>%
  summarise(complete_data = n() == last_spi_year - first_spi_year + 1 &
              all(!is.na(p2_services) & !is.na(p4_sources) & !is.na(p5_infra)) & all(!is.na(log_gdppc)),
            .groups = "drop") %>%
  group_by(eroding_country) %>%
  summarise(countries = n(), dropped_for_missing_data = sum(!complete_data),
            share_dropped = mean(!complete_data), .groups = "drop")
write_csv(countries_dropped, "../results/tables/16_countries_dropped_from_erosion_sample.csv")
print(countries_dropped)

# 3. Linear probability models with country and year fixed effects -------------
fit_missingness <- function(data, outcome, regressors, setup) {
  f <- reformulate(c(regressors, "factor(country_code)", "factor(year)"), response = outcome)
  m <- lm(f, data = data)
  V <- vcovCL(m, cluster = ~country_code, type = "HC1")
  share_missing <- mean(data[[outcome]])
  tibble(setup = setup, outcome = outcome, term = regressors,
         estimate = coef(m)[regressors], std_error = sqrt(diag(V)[regressors]),
         n_obs = nobs(m), n_countries = n_distinct(data$country_code),
         share_missing = share_missing) %>%
    mutate(p_value = 2 * pnorm(-abs(estimate / std_error)),
           ci_low = estimate - 1.96 * std_error, ci_high = estimate + 1.96 * std_error)
}

local_projection_universe <- spi_years_panel %>% filter(!is.na(eiu_change_3yr))

missingness_models <- bind_rows(
  lapply(missing_outcomes, function(y) fit_missingness(erosion_universe, y, "after_erosion_onset",
                                                       "Erosion onset (V-Dem episodes)")),
  lapply(missing_outcomes, function(y) fit_missingness(local_projection_universe, y, c("eiu_rise_3yr", "eiu_fall_3yr"),
                                                       "EIU 3-year change"))
)
write_csv(missingness_models, "../results/tables/16_spi_missingness_models.csv")
print(missingness_models %>% mutate(across(where(is.numeric), ~round(.x, 4))), width = Inf)
