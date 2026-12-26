# 21 Appendix A Tables A1-A3 and Appendix B codebook (Table B1) for the current sample.
# The submitted paper's Tables A1-A3 and B1 described the old SDG-era sample (167 countries, 2004-2023,
# SDG Index, overall SPI, SCI). This file rebuilds them for the panel every model now draws on:
# all countries with a score on SPI Pillar 2, 4 or 5 in at least one year from 2016 to 2023
# (data_processing/build_analysis_panel.R).
#   Table A1: coverage of each variable (country-years with data, countries, missing share), 2016-2023
#   Table A2: number of countries with data, by year, plus erosion onsets in the erosion models' sample
#   Table A3: summary statistics of each variable
#   Table B1: codebook (variable, code name, source, scale), with the observed range in this panel
# The three-year changes in democracy are summarized over 2017-2023, the years every model estimates.
# The SDG Index (Appendix C only) comes from merged_full_NEW.csv for the same countries and years.
# Run from analysis/:  Rscript 21_appendix_a_tables_codebook.R
# Outputs: results/tables/21_table_a1_coverage.csv, 21_table_a2_countries_by_year.csv,
#          21_table_a3_summary_statistics.csv, 21_table_b1_codebook.csv

source("../data_processing/settings.R")
source("helpers.R")
panel <- load_analysis_panel()

sdg_index <- read_csv("../data/output_datasets/merged_full_NEW.csv", show_col_types = FALSE) %>%
  select(country_code, year, sdg_overall)

appendix_panel <- panel %>%
  filter(year >= first_spi_year, year <= last_spi_year) %>%
  left_join(sdg_index, by = c("country_code", "year"))

# Variables in the order they appear in the tables. first_year = first year the variable is summarized.
table_variables <- tribble(
  ~code_name,             ~label,                                                     ~first_year,
  "p2_services",          "Dissemination (SPI Pillar 2)",                             first_spi_year,
  "p4_sources",           "Production (SPI Pillar 4)",                                first_spi_year,
  "p5_infra",             "Infrastructure (SPI Pillar 5)",                            first_spi_year,
  "spi_comp",             "Overall SPI",                                        first_spi_year,
  "eiu_score",            "EIU Democracy Index",                                      first_spi_year,
  "eiu_change_3yr",       "Three-year change, EIU index",                             first_spi_year + 1,
  "polyarchy_score",      "V-Dem electoral democracy index",                          first_spi_year,
  "polyarchy_change_3yr", "Three-year change, V-Dem index",                           first_spi_year + 1,
  "log_gdppc",            "Log GDP per capita",                                       first_spi_year,
  "armed_conflict",       "Armed conflict",                                           first_spi_year,
  "sdg_overall",          "SDG Index",                                                first_spi_year
)

n_panel_countries <- n_distinct(appendix_panel$country_code)

values_of <- function(code_name, first_year) {
  appendix_panel %>% filter(year >= first_year) %>%
    select(country_code, year, value = all_of(code_name))
}

# Table A1: coverage -----------------------------------------------------------------
table_a1_coverage <- bind_rows(lapply(seq_len(nrow(table_variables)), function(i) {
  v <- values_of(table_variables$code_name[i], table_variables$first_year[i])
  observed <- v %>% filter(!is.na(value))
  tibble(variable = table_variables$label[i],
         code_name = table_variables$code_name[i],
         years = paste0(table_variables$first_year[i], "-", last_spi_year),
         possible_country_years = nrow(v),
         country_years_with_data = nrow(observed),
         countries_with_data = n_distinct(observed$country_code),
         missing_country_years = nrow(v) - nrow(observed),
         missing_percent = round(100 * (nrow(v) - nrow(observed)) / nrow(v), 1))
}))

# Table A2: countries with data, by year --------------------------------------------
cs_sample <- panel %>%     # same rule as analysis/02_cs_erosion.Rmd
  filter(year >= first_spi_year, year <= last_spi_year, in_erosion_sample) %>%
  group_by(country_code) %>%
  filter(n() == last_spi_year - first_spi_year + 1,
         all(!is.na(p2_services) & !is.na(p4_sources) & !is.na(p5_infra)),
         all(!is.na(log_gdppc))) %>%
  ungroup()
erosion_onsets_by_year <- cs_sample %>% distinct(country_code, erosion_onset_year) %>%
  filter(erosion_onset_year > 0) %>% count(year = erosion_onset_year, name = "erosion_onsets")

by_year_variables <- c("p2_services", "p4_sources", "p5_infra", "eiu_score",
                       "polyarchy_score", "log_gdppc", "sdg_overall")
table_a2_countries_by_year <- appendix_panel %>%
  group_by(year) %>%
  summarise(across(all_of(by_year_variables), ~ sum(!is.na(.x))), .groups = "drop") %>%
  left_join(erosion_onsets_by_year, by = "year") %>%
  mutate(erosion_onsets = ifelse(year == first_spi_year, NA, coalesce(erosion_onsets, 0L)))

# Table A3: summary statistics --------------------------------------------------------
table_a3_summary <- bind_rows(lapply(seq_len(nrow(table_variables)), function(i) {
  x <- values_of(table_variables$code_name[i], table_variables$first_year[i]) %>%
    filter(!is.na(value)) %>% pull(value)
  tibble(variable = table_variables$label[i], code_name = table_variables$code_name[i],
         country_years = length(x), minimum = min(x), median = median(x), mean = mean(x),
         standard_deviation = sd(x), maximum = max(x))
})) %>% mutate(across(minimum:maximum, ~ round(.x, 2)))

# Rises and falls (2017-2023): how many country-years fall, rise or stay the same
change_counts <- appendix_panel %>% filter(year > first_spi_year) %>%
  summarise(across(c(eiu_change_3yr, polyarchy_change_3yr),
                   list(falls = ~ sum(.x < 0, na.rm = TRUE), rises = ~ sum(.x > 0, na.rm = TRUE),
                        no_change = ~ sum(.x == 0, na.rm = TRUE))))

# Table B1: codebook --------------------------------------------------------------
codebook <- tribble(
  ~variable, ~code_name, ~source, ~scale,
  "Country code", "country_code", "ISO 3166-1 alpha-3 code", "Identifier",
  "Year", "year", "Calendar year", "2016-2023 (democracy changes from 2017)",
  "Dissemination (SPI Pillar 2, data services)", "p2_services",
    "World Bank Statistical Performance Indicators (Dang et al., 2023)", "Continuous, 0-100",
  "Production (SPI Pillar 4, data sources)", "p4_sources",
    "World Bank Statistical Performance Indicators (Dang et al., 2023)", "Continuous, 0-100",
  "Infrastructure (SPI Pillar 5, data infrastructure)", "p5_infra",
    "World Bank Statistical Performance Indicators (Dang et al., 2023)", "Continuous, 0-100",
  "Overall SPI score (Appendix D)", "spi_comp",
    "World Bank Statistical Performance Indicators (Dang et al., 2023)", "Continuous, 0-100",
  "Growth statistics: System of National Accounts version and national accounts base year", "p5_01_national_accounts_sna, p5_02_national_accounts_base",
    "SPI Pillar 5 items (Dang et al., 2023)", "0, 50 or 100 per item",
  "Price statistics: consumer price index base year", "p5_04_cpi_base_year",
    "SPI Pillar 5 item (Dang et al., 2023)", "0, 50 or 100",
  "National accounts and price indexes scores (Appendix G)", "national_accounts_score, price_indexes_score",
    "Open Data Watch, Open Data Inventory", "Continuous, 0-100",
  "EIU Democracy Index", "eiu_score",
    "Economist Intelligence Unit (2024), via Our World in Data (Herre et al., 2013)", "Continuous, 0-10",
  "Rise in the EIU Democracy Index", "eiu_rise_3yr",
    "Computed: score in year t minus score in year t-3, if positive; otherwise 0", "Continuous, 0 or more",
  "Fall in the EIU Democracy Index", "eiu_fall_3yr",
    "Computed: size of the drop from year t-3 to year t, if negative; otherwise 0", "Continuous, 0 or more",
  "V-Dem electoral democracy index (polyarchy, x10) (Appendix F)", "polyarchy_score",
    "V-Dem, as included in the Episodes of Regime Transformation data (Maerz et al., 2024)", "Continuous, 0-10",
  "Rise and fall in the V-Dem electoral democracy index (Appendix F)", "polyarchy_rise_3yr, polyarchy_fall_3yr",
    "Computed as for the EIU index", "Continuous, 0 or more",
  "Onset of democratic erosion", "erosion_onset_year",
    "First year of an autocratization episode, V-Dem Episodes of Regime Transformation (Maerz et al., 2024)", "Year, 2017-2023; 0 = no onset",
  "Log GDP per capita", "log_gdppc",
    "World Bank World Development Indicators", "Continuous, natural log",
  "Armed conflict", "armed_conflict",
    "UCDP/PRIO Armed Conflict Dataset (Gleditsch et al., 2002)", "Binary: 1 = government is a party to an armed conflict with 25 or more battle deaths",
  "SDG Index (Appendix C)", "sdg_overall",
    "Sustainable Development Report 2024 (Sachs et al., 2024)", "Continuous, 0-100"
)

dir.create("../results/tables", showWarnings = FALSE, recursive = TRUE)
write_csv(table_a1_coverage, "../results/tables/21_table_a1_coverage.csv")
write_csv(table_a2_countries_by_year, "../results/tables/21_table_a2_countries_by_year.csv")
write_csv(table_a3_summary, "../results/tables/21_table_a3_summary_statistics.csv")
write_csv(codebook, "../results/tables/21_table_b1_codebook.csv")

cat("Panel:", n_panel_countries, "countries,", nrow(appendix_panel), "country-years,",
    first_spi_year, "-", last_spi_year, "\n")
cat("Erosion models:", n_distinct(cs_sample$country_code), "countries,",
    sum(erosion_onsets_by_year$erosion_onsets), "onsets\n")
print(as.data.frame(table_a1_coverage), right = FALSE)
print(as.data.frame(table_a2_countries_by_year))
print(as.data.frame(table_a3_summary), right = FALSE)
print(as.data.frame(change_counts))
