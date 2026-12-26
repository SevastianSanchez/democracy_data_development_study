# 20 Appendix D: overall statistical capacity around the onset of democratic erosion
# Does the OVERALL SPI score move around erosion onset? Same design as the main erosion models (file 02):
# Callaway & Sant'Anna (2021), V-Dem ERT erosion onsets 2017-2023, countries not yet eroding as controls,
# log GDP per capita and armed conflict from the year before onset, universal base period (t-1), event times
# -3..+3, country-level bootstrap. Countries and years are compared with themselves and with controls in the
# same calendar years, which plays the role of country and year fixed effects.
# Sample: the file 02 pillar sample (all three studied pillars and GDP in every year 2016-2023), further kept to
# countries with the outcome in every year, so the overall score is compared on the same countries as the pillars.
# Outcomes: overall SPI (simple average of the five pillars) and SPI without Pillar 3 (average of Pillars 1, 2,
# 4, 5; Pillar 3 is built from SDG indicator availability, see file 19).
# Run from analysis/:  Rscript 20_appendix_d_overall_spi_erosion.R

source("../data_processing/settings.R")
source("helpers.R")
suppressPackageStartupMessages(library(did))

# Samples (file 02 rule) ------------------------------------------------------------------------------------------
pillar_scores_1_and_3 <- read_csv("../data/output_datasets/merged_full_NEW.csv", show_col_types = FALSE) %>%
  select(country_code, year, p1_use, p3_products)
erosion_panel <- load_analysis_panel() %>%
  left_join(pillar_scores_1_and_3, by = c("country_code", "year")) %>%
  mutate(spi_without_pillar3 = (p1_use + p2_services + p4_sources + p5_infra) / 4) %>%
  filter(year >= first_spi_year, year <= last_spi_year, in_erosion_sample) %>%
  group_by(country_code) %>%
  filter(n() == last_spi_year - first_spi_year + 1,
         all(!is.na(p2_services) & !is.na(p4_sources) & !is.na(p5_infra)),
         all(!is.na(log_gdppc))) %>%
  ungroup()

overall_outcomes <- c(overall_spi = "spi_comp", spi_without_pillar3 = "spi_without_pillar3")
outcome_sample <- function(outcome_column) {
  erosion_panel %>% group_by(country_code) %>%
    filter(all(!is.na(.data[[outcome_column]]))) %>% ungroup() %>%
    mutate(country_id = as.integer(factor(country_code)))
}

fit_overall_cs <- function(outcome) {
  data <- outcome_sample(overall_outcomes[[outcome]])
  set.seed(random_seed)
  group_time_effects <- att_gt(yname = overall_outcomes[[outcome]], tname = "year", idname = "country_id",
                               gname = "erosion_onset_year", xformla = cs_controls, data = data,
                               control_group = "notyettreated", base_period = "universal",
                               bstrap = TRUE, biters = bootstrap_draws, clustervars = "country_id",
                               print_details = FALSE)
  event_study <- aggte(group_time_effects, type = "dynamic", min_e = cs_min_event_time, max_e = cs_max_event_time,
                       bstrap = TRUE, biters = bootstrap_draws, na.rm = TRUE)
  # Joint pre-onset Wald test (t-3, t-2 jointly zero), as in file 17
  pre <- which(event_study$egt %in% c(-3, -2))
  influence <- event_study$inf.function$dynamic.inf.func.e[, pre, drop = FALSE]
  pre_vcov <- crossprod(influence) / nrow(influence)^2
  pre_wald <- as.numeric(t(event_study$att.egt[pre]) %*% solve(pre_vcov) %*% event_study$att.egt[pre])
  tibble(outcome = outcome, countries = n_distinct(data$country_code),
         onsets = n_distinct(data$country_code[data$erosion_onset_year > 0]),
         country_years = nrow(data),
         event_time = event_study$egt, estimate = event_study$att.egt, std_error = event_study$se.egt,
         average_post_onset = event_study$overall.att, average_post_onset_se = event_study$overall.se,
         pre_onset_joint_p_value = pchisq(pre_wald, df = length(pre), lower.tail = FALSE))
}

overall_spi_estimates <- bind_rows(lapply(names(overall_outcomes), fit_overall_cs)) %>%
  mutate(ci_low = estimate - 1.96 * std_error, ci_high = estimate + 1.96 * std_error,
         p_value = 2 * pnorm(-abs(estimate / std_error)),
         average_post_onset_p_value = 2 * pnorm(-abs(average_post_onset / average_post_onset_se)))
write_csv(overall_spi_estimates, "../results/tables/20_overall_spi_erosion_estimates.csv")
overall_spi_estimates %>% mutate(across(where(is.numeric), ~round(.x, 3))) %>% print(n = Inf, width = Inf)

# Context: pillar estimates from the main erosion models (file 02), on the same scale
pillar_estimates <- read_csv("../results/tables/02_cs_erosion_estimates.csv", show_col_types = FALSE)

# Figure D1: overall SPI with the three pillars for comparison ------------------------------------------------------
series_labels <- c(overall_spi    = "Overall SPI (all five pillars)",
                   dissemination  = "Dissemination (Pillar 2)",
                   production     = "Production (Pillar 4)",
                   infrastructure = "Infrastructure (Pillar 5)")
series_colours <- setNames(c("#567b81", "#af5265", "#7D7C84", "#f9b97f"), series_labels)
figure_data <- bind_rows(
  overall_spi_estimates %>% filter(outcome == "overall_spi") %>%
    transmute(series = outcome, event_time, estimate, ci_low, ci_high),
  pillar_estimates %>% transmute(series = dimension, event_time, estimate, ci_low, ci_high)) %>%
  # reference year t-1 is 0 by construction; give it a zero-width interval so the band is drawn through it
  mutate(ci_low = ifelse(event_time == -1, 0, ci_low), ci_high = ifelse(event_time == -1, 0, ci_high),
         series = factor(series_labels[series], levels = series_labels),
         is_overall = series == series_labels[["overall_spi"]])
# End-of-line labels; production and overall SPI end close together, so their labels are pulled apart
label_positions <- figure_data %>% filter(event_time == cs_max_event_time) %>%
  mutate(label_y = estimate + case_when(series == series_labels[["production"]] ~ 0.3,
                                        series == series_labels[["overall_spi"]] ~ -0.3, TRUE ~ 0))

figure_d1 <- ggplot(figure_data, aes(event_time, estimate, colour = series)) +
  geom_hline(yintercept = 0, colour = "grey40") +
  geom_vline(xintercept = -0.5, linetype = 2, colour = "grey70") +
  geom_ribbon(data = figure_data %>% filter(is_overall), aes(ymin = ci_low, ymax = ci_high),
              fill = "#567b81", alpha = 0.15, colour = NA) +
  geom_line(data = figure_data %>% filter(!is_overall), linewidth = 0.6, alpha = 0.8) +
  geom_line(data = figure_data %>% filter(is_overall), linewidth = 1.3) +
  geom_point(data = figure_data %>% filter(is_overall), size = 2.4) +
  geom_text(data = label_positions, aes(y = label_y, label = series), hjust = 0, nudge_x = 0.12, size = 3.4,
            fontface = ifelse(label_positions$is_overall, "bold", "plain")) +
  scale_colour_manual(values = series_colours, guide = "none") +
  scale_x_continuous(breaks = cs_min_event_time:cs_max_event_time,
                     labels = c("t-3", "t-2", "t-1", "t", "t+1", "t+2", "t+3"),
                     expand = expansion(mult = c(0.03, 0.45))) +
  labs(x = "Years relative to erosion onset (t = onset year; t-1 = reference year)",
       y = "Change in score relative to t-1 (points)") +
  theme_minimal(base_size = 11) +
  theme(panel.grid.minor = element_blank(), panel.grid.major.x = element_blank())
dir.create("../results/figures/appendix", showWarnings = FALSE, recursive = TRUE)
ggsave("../results/figures/appendix/figureD1_overall_spi_erosion.png", figure_d1,
       width = 8.5, height = 4.6, dpi = 300, bg = "white")
