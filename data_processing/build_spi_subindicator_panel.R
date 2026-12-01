# Adds the SPI sub-indicators of Pillar 2 (dissemination) and Pillar 5 (infrastructure)
# to the analysis panel, so file 06 can run the same models on each part.
# Inputs : data/output_datasets/analysis_panel.csv (from build_analysis_panel.R)
#          data/input_data/spi_index_2026-12-01.csv (World Bank SPI_index.csv, downloaded 2026-12-01 from
#            https://raw.githubusercontent.com/worldbank/SPI/refs/heads/master/03_output_data/SPI_index.csv)
# Output : data/output_datasets/spi_subindicator_panel.csv
# Run from the repository root.
#
# How the SPI builds these pillars (checked against the file):
#   Pillar 2 = mean of 3 dimensions x 100: 2.1 IMF data dissemination standard (SDDS/e-GDDS: 0, 0.5, 1),
#     2.2 openness of official data (ODIN openness, itself the mean of 5 parts), 2.4 microdata catalog (NADA: 0/1).
#   Pillar 5 = dimension 5.2 only x 100 = mean of 10 standards-and-methods items (0, 0.5, 1).
#     Dimensions 5.1 (statistical legislation) and 5.5 (financing) are in the file but NOT in the pillar
#     score, and cover only 36 countries in 2016-2018, so they are not used.
# All sub-indicators are put on 0-100 so their coefficients read in the same points as the pillar.
# Missing is coded -99 in the source file.

suppressPackageStartupMessages({library(dplyr); library(readr)})
source("data_processing/settings.R")

subindicators <- c(
  # dissemination (Pillar 2)
  p2_d21_imf_standard      = "SPI.DIM2.1.INDEX",
  p2_d22_openness          = "SPI.DIM2.2.INDEX",
  p2_d22a_machine_readable = "SPI.D2.2.Machine.readable",
  p2_d22b_non_proprietary  = "SPI.D2.2.Non.proprietary",
  p2_d22c_download_options = "SPI.D2.2.Download.options",
  p2_d22d_metadata         = "SPI.D2.2.Metadata.available",
  p2_d22e_terms_of_use     = "SPI.D2.2.Terms.of.use",
  p2_d24_microdata_catalog = "SPI.DIM2.4.INDEX",
  # infrastructure (Pillar 5 = dimension 5.2, standards and methods)
  p5_01_national_accounts_sna   = "SPI.D5.2.1.SNAU",
  p5_02_national_accounts_base  = "SPI.D5.2.2.NABY",
  p5_03_industry_classification = "SPI.D5.2.3.CNIN",
  p5_04_cpi_base_year           = "SPI.D5.2.4.CPIBY",
  p5_05_household_consumption   = "SPI.D5.2.5.HOUS",
  p5_06_employment_status       = "SPI.D5.2.6.EMPL",
  p5_07_government_finance      = "SPI.D5.2.7.CGOV",
  p5_08_financial_soundness     = "SPI.D5.2.8.FINA",
  p5_09_monetary_financial      = "SPI.D5.2.9.MONY",
  p5_10_business_process_gsbpm  = "SPI.D5.2.10.GSBP",
  # pillars from the same download, to check they match the pillar results
  p2_pillar_current_spi = "SPI.INDEX.PIL2",
  p5_pillar_current_spi = "SPI.INDEX.PIL5")

spi <- read_csv("data/input_data/spi_index_2026-12-01.csv", show_col_types = FALSE)
spi <- spi %>% select(country_code = iso3c, year = date, all_of(subindicators)) %>%
  mutate(across(all_of(names(subindicators)), ~ ifelse(.x == -99, NA, .x))) %>%
  mutate(across(starts_with("p2_d") | starts_with("p5_0") | starts_with("p5_1"), ~ .x * 100)) %>%
  filter(year >= first_spi_year, year <= last_spi_year)

# Checks: pillar 2 = mean of its 3 dimensions, pillar 5 = mean of its 10 items
stopifnot(max(abs(spi$p2_pillar_current_spi -
                  rowMeans(spi[, c("p2_d21_imf_standard", "p2_d22_openness", "p2_d24_microdata_catalog")])),
              na.rm = TRUE) < 1e-6)
stopifnot(max(abs(spi$p5_pillar_current_spi - rowMeans(spi[, grep("^p5_[01][0-9]_", names(spi))])),
              na.rm = TRUE) < 1e-6)

panel <- read_csv("data/output_datasets/analysis_panel.csv", show_col_types = FALSE)
out <- panel %>% left_join(spi, by = c("country_code", "year"))
stopifnot(nrow(out) == nrow(panel))
write_csv(out, "data/output_datasets/spi_subindicator_panel.csv")
cat("Rows:", nrow(out), " countries with any sub-indicator:",
    n_distinct(out$country_code[!is.na(out$p5_01_national_accounts_sna)]), "\n")
