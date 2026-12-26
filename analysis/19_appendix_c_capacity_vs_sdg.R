# 19 Appendix C: statistical capacity (SPI without Pillar 3) and SDG Index scores, a descriptive check
# The paper estimates only the first link of Figure 1 (changes in democracy -> dimensions of statistical capacity).
# This file describes the second link (statistical capacity -> SDG performance) without a causal claim.
# Pillar 3 (data products) is left out of the capacity score because it is built largely from the availability of
# SDG indicators, so it would mechanically track SDG Index coverage and scores (Landau, Jutting & MacFeely 2025).
# SPI without Pillar 3 = simple average of Pillars 1, 2, 4 and 5 (the overall SPI is the simple average of all five;
# checked: identical to spi_comp to 1e-13 where all five exist).
# Two descriptive associations, for the combined score and for each pillar separately:
#   1. Between countries: Pearson correlation of country averages over 2016-2023.
#   2. Within countries: regression of the SDG Index on the capacity score with country and year fixed effects and
#      log GDP per capita, standard errors clustered by country. Reported per 10 SPI points.
# Sample: run 6 analysis countries (analysis_panel.csv), 2016-2023, country-years with both scores.
# SDG Index = sdg_overall in merged_full_NEW.csv (Sachs et al., Sustainable Development Report 2024).
# Run from analysis/:  Rscript 19_appendix_c_capacity_vs_sdg.R

source("../data_processing/settings.R")
source("helpers.R")
suppressPackageStartupMessages({ library(fixest); library(ggrepel); library(patchwork) })

# Data ------------------------------------------------------------------------------------------------------------
analysis_countries <- load_analysis_panel() %>% distinct(country_code) %>% pull()
capacity_sdg_panel <- read_csv("../data/output_datasets/merged_full_NEW.csv", show_col_types = FALSE) %>%
  filter(country_code %in% analysis_countries, year >= first_spi_year, year <= last_spi_year) %>%
  select(country_name, country_code, year, sdg_overall, spi_comp, log_gdppc,
         p1_use, p2_services, p3_products, p4_sources, p5_infra) %>%
  mutate(spi_without_pillar3 = (p1_use + p2_services + p4_sources + p5_infra) / 4)

capacity_measures <- c(spi_without_pillar3 = "SPI without Pillar 3",
                       p1_use              = "Data use (SPI Pillar 1)",
                       p2_services         = "Dissemination (SPI Pillar 2)",
                       p4_sources          = "Production (SPI Pillar 4)",
                       p5_infra            = "Infrastructure (SPI Pillar 5)",
                       p3_products         = "Data products (SPI Pillar 3, left out)")

# Associations ----------------------------------------------------------------------------------------------------
describe_association <- function(measure) {
  measure_data <- capacity_sdg_panel %>%
    select(country_code, year, sdg_overall, log_gdppc, capacity_score = all_of(measure)) %>%
    filter(!is.na(sdg_overall), !is.na(capacity_score))
  country_averages <- measure_data %>% group_by(country_code) %>%
    summarise(sdg_overall = mean(sdg_overall), capacity_score = mean(capacity_score), .groups = "drop")
  correlation_test <- cor.test(country_averages$capacity_score, country_averages$sdg_overall)
  within_model <- feols(sdg_overall ~ capacity_score + log_gdppc | country_code + year,
                        data = measure_data %>% filter(!is.na(log_gdppc)), cluster = ~country_code)
  tibble(measure = measure, label = capacity_measures[[measure]],
         between_correlation = unname(correlation_test$estimate),
         between_p_value = correlation_test$p.value,
         countries_between = nrow(country_averages),
         within_per_10_points = 10 * unname(coef(within_model)["capacity_score"]),
         within_se_per_10_points = 10 * unname(se(within_model)["capacity_score"]),
         within_p_value = unname(pvalue(within_model)["capacity_score"]),
         country_years_within = nobs(within_model),
         countries_within = length(unique(measure_data$country_code[!is.na(measure_data$log_gdppc)])))
}
capacity_sdg_associations <- bind_rows(lapply(names(capacity_measures), describe_association))
write_csv(capacity_sdg_associations, "../results/tables/19_capacity_sdg_associations.csv")
capacity_sdg_associations %>% mutate(across(where(is.numeric), ~round(.x, 3))) %>% print(width = Inf)

# How much of the SDG Index's movement is within countries? (context for the text)
sdg_variance_split <- capacity_sdg_panel %>% filter(!is.na(sdg_overall), !is.na(spi_without_pillar3)) %>%
  group_by(country_code) %>% mutate(within_part = sdg_overall - mean(sdg_overall)) %>% ungroup() %>%
  summarise(total_sd = sd(sdg_overall), within_sd = sd(within_part),
            average_change_2016_2023 = mean(sdg_overall[year == last_spi_year]) - mean(sdg_overall[year == first_spi_year]))
print(sdg_variance_split)

# Figure C1 -------------------------------------------------------------------------------------------------------
figure_sample <- capacity_sdg_panel %>% filter(!is.na(sdg_overall), !is.na(spi_without_pillar3))
country_averages <- figure_sample %>% group_by(country_code, country_name) %>%
  summarise(sdg_overall = mean(sdg_overall), spi_without_pillar3 = mean(spi_without_pillar3), .groups = "drop") %>%
  mutate(residual = resid(lm(sdg_overall ~ spi_without_pillar3, data = pick(everything()))))
labelled_countries <- country_averages %>% slice_max(abs(residual), n = 6)

# Within-country panel: both scores net of country and year averages (two-way demeaned), the variation the
# fixed-effects regression uses (before the GDP control).
two_way_demean <- function(value, country, year) {
  fit <- feols(value ~ 1 | country + year, data = data.frame(value, country, year))
  resid(fit)
}
within_sample <- figure_sample %>%
  mutate(sdg_within = two_way_demean(sdg_overall, country_code, year),
         spi_within = two_way_demean(spi_without_pillar3, country_code, year))

between_r <- capacity_sdg_associations %>% filter(measure == "spi_without_pillar3") %>% pull(between_correlation)
within_r <- cor(within_sample$spi_within, within_sample$sdg_within)

panel_between <- ggplot(country_averages, aes(spi_without_pillar3, sdg_overall)) +
  geom_point(colour = "#567b81", alpha = 0.75, size = 1.8) +
  geom_smooth(method = "lm", formula = y ~ x, se = FALSE, colour = "#af5265", linewidth = 0.8) +
  geom_text_repel(data = labelled_countries, aes(label = country_name), size = 3, colour = "#7D7C84",
                  min.segment.length = 0, seed = random_seed) +
  annotate("text", x = min(country_averages$spi_without_pillar3), y = max(country_averages$sdg_overall),
           label = sprintf("r = %.2f", between_r), hjust = 0, vjust = 1, colour = "#af5265", size = 3.6) +
  labs(title = "A. Between countries (averages, 2016 to 2023)",
       x = "SPI without Pillar 3 (0-100)", y = "SDG Index score (0-100)") +
  theme_minimal(base_size = 11) +
  theme(panel.grid.minor = element_blank(), plot.title = element_text(size = 11, face = "bold"))

panel_within <- ggplot(within_sample, aes(spi_within, sdg_within)) +
  geom_hline(yintercept = 0, colour = "grey85") + geom_vline(xintercept = 0, colour = "grey85") +
  geom_point(colour = "#7D7C84", alpha = 0.35, size = 1.2) +
  geom_smooth(method = "lm", formula = y ~ x, se = FALSE, colour = "#af5265", linewidth = 0.8) +
  annotate("text", x = min(within_sample$spi_within), y = max(within_sample$sdg_within),
           label = sprintf("r = %.2f", within_r), hjust = 0, vjust = 1, colour = "#af5265", size = 3.6) +
  labs(title = "B. Within countries (changes over time)",
       x = "SPI without Pillar 3, net of country and year averages (points)",
       y = "SDG Index score, net of country\nand year averages (points)") +
  theme_minimal(base_size = 11) +
  theme(panel.grid.minor = element_blank(), plot.title = element_text(size = 11, face = "bold"))

figure_c1 <- panel_between + panel_within
dir.create("../results/figures/appendix", showWarnings = FALSE, recursive = TRUE)
ggsave("../results/figures/appendix/figureC1_capacity_vs_sdg.png", figure_c1,
       width = 11, height = 4.6, dpi = 300, bg = "white")
cat("Figure sample:", nrow(figure_sample), "country-years,", n_distinct(figure_sample$country_code),
    "countries; within-country r =", round(within_r, 3), "\n")
