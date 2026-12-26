# 17 Parallel trends checks for the erosion models (estimations 7-9, file 02); CAUSAL CLAIMS concern
# The Callaway & Sant'Anna estimates in file 02 rely on parallel trends: without erosion, eroding countries'
# SPI pillar scores would have moved like those of countries not yet eroding. That cannot be observed, so
# this file runs two checks for each pillar studied (dissemination P2, production P4, infrastructure P5):
# The same two checks are run on the exploratory growth-vs-price gap (file 08: average of the System of National
# Accounts version and national accounts base-year items minus the CPI base-year item), the outcome behind the
# infrastructure rise and the only erosion result significant at the 5% level.
#   1. Joint pre-onset test: are the before-onset estimates (t-3 and t-2; t-1 is the reference year and
#      fixed at 0) jointly zero? Wald test with the covariance matrix from the country-level influence
#      functions of the did package (the same functions file 02 uses for Test C).
#   2. HonestDiD sensitivity analysis (Rambachan & Roth 2023, Review of Economic Studies), relative-magnitudes
#      restriction: after onset, the departure from parallel trends in any one year may be up to M-bar times
#      the largest year-to-year departure seen before onset. For each pillar and target effect, the
#      "breakdown value" is the largest M-bar at which the robust 95% confidence interval still excludes zero.
#      Targets: the average effect over the onset year and the three years after (t to t+3), and each
#      post-onset year on its own.
# Same sample, controls and estimator as file 02 (126 countries, 26 onsets 2017-2023; log GDP per capita and
# armed conflict from the year before onset; not-yet-eroding countries as controls; universal base period).
# Run from analysis/:  Rscript 17_parallel_trends_checks.R
# Packages: did (2.1.2), HonestDiD (GitHub asheshrambachan/HonestDiD), dplyr, readr, tidyr, ggplot2.

source("../data_processing/settings.R")
source("helpers.R")
suppressPackageStartupMessages({ library(did); library(HonestDiD) })

# Samples ---------------------------------------------------------------------------------
# Pillars: identical to file 02. Growth-vs-price gap: identical to file 08 (same countries, further kept to
# those with the national accounts and CPI base-year items in every year).
erosion_sample_rule <- function(data) {
  data %>%
    filter(year >= first_spi_year, year <= last_spi_year, in_erosion_sample) %>%
    group_by(country_code) %>%
    filter(n() == last_spi_year - first_spi_year + 1,
           all(!is.na(p2_services) & !is.na(p4_sources) & !is.na(p5_infra)),
           all(!is.na(log_gdppc))) %>%
    ungroup()
}
pillar_sample <- erosion_sample_rule(load_analysis_panel()) %>%
  mutate(country_id = as.integer(factor(country_code)))
gap_sample <- read_csv("../data/output_datasets/spi_subindicator_panel.csv", show_col_types = FALSE) %>%
  mutate(growth_statistics = (p5_01_national_accounts_sna + p5_02_national_accounts_base) / 2,
         gap_growth_minus_price = growth_statistics - p5_04_cpi_base_year) %>%
  erosion_sample_rule() %>%
  group_by(country_code) %>%
  filter(all(!is.na(growth_statistics) & !is.na(p5_04_cpi_base_year))) %>%
  ungroup() %>%
  mutate(country_id = as.integer(factor(country_code)))
sample_size <- function(data) c(countries = n_distinct(data$country_code),
                                onsets = n_distinct(data$country_code[data$erosion_onset_year > 0]))
cat("Pillars:", sample_size(pillar_sample), " Growth-vs-price gap:", sample_size(gap_sample), "\n")

# Event-study estimates, as in files 02 and 08 -------------------------------------------------
outcomes <- c(pillars, growth_vs_price_gap = "gap_growth_minus_price")
outcome_samples <- list(dissemination = pillar_sample, production = pillar_sample,
                        infrastructure = pillar_sample, growth_vs_price_gap = gap_sample)
fit_erosion_event_study <- function(outcome) {
  set.seed(random_seed)
  group_time_effects <- att_gt(yname = outcomes[[outcome]], tname = "year", idname = "country_id",
                               gname = "erosion_onset_year", xformla = cs_controls, data = outcome_samples[[outcome]],
                               control_group = "notyettreated", base_period = "universal", bstrap = TRUE,
                               biters = bootstrap_draws, clustervars = "country_id", print_details = FALSE)
  aggte(group_time_effects, type = "dynamic", min_e = cs_min_event_time, max_e = cs_max_event_time,
        bstrap = TRUE, biters = bootstrap_draws, na.rm = TRUE)
}
event_studies <- sapply(names(outcomes), fit_erosion_event_study, simplify = FALSE)

# Estimates and covariance matrix without the reference year (t-1, fixed at 0).
# Covariance = influence functions' cross-product / n^2 (as in HonestDiD's did example).
event_study_pieces <- function(event_study) {
  keep <- event_study$egt != -1
  influence <- event_study$inf.function$dynamic.inf.func.e[, keep, drop = FALSE]
  list(event_time = event_study$egt[keep],
       estimate = event_study$att.egt[keep],
       covariance = crossprod(influence) / nrow(influence)^2)
}
pieces <- lapply(event_studies, event_study_pieces)

# 1. Joint pre-onset test ---------------------------------------------------------------------
joint_pretest <- bind_rows(lapply(names(pieces), function(outcome) {
  p <- pieces[[outcome]]
  pre <- p$event_time < 0
  b <- p$estimate[pre]
  V <- p$covariance[pre, pre]
  wald <- as.numeric(t(b) %*% solve(V) %*% b)
  tibble(outcome = outcome, variable = outcomes[[outcome]],
         pre_onset_years_tested = paste(p$event_time[pre], collapse = ", "),
         estimate_t_minus_3 = b[p$event_time[pre] == -3], estimate_t_minus_2 = b[p$event_time[pre] == -2],
         se_t_minus_3 = sqrt(V[1, 1]), se_t_minus_2 = sqrt(V[2, 2]),
         wald_statistic = wald, degrees_of_freedom = sum(pre),
         joint_p_value = pchisq(wald, df = sum(pre), lower.tail = FALSE),
         countries = sample_size(outcome_samples[[outcome]])[["countries"]],
         onsets = sample_size(outcome_samples[[outcome]])[["onsets"]])
}))
write_csv(joint_pretest, "../results/tables/17_joint_pre_onset_test.csv")
print(joint_pretest %>% mutate(across(where(is.numeric), ~round(.x, 3))), width = Inf)

# 2. HonestDiD relative-magnitudes sensitivity -----------------------------------------------
post_targets <- list(average_t_to_t3 = rep(1 / 4, 4),
                     t  = c(1, 0, 0, 0), t1 = c(0, 1, 0, 0), t2 = c(0, 0, 1, 0), t3 = c(0, 0, 0, 1))
target_labels <- c(average_t_to_t3 = "Average, onset year to three years after",
                   t = "Onset year (t)", t1 = "One year after (t+1)",
                   t2 = "Two years after (t+2)", t3 = "Three years after (t+3)")
mbar_step <- 0.05
mbar_max  <- 3

robust_interval <- function(p, l_vec, mbar, alpha) {
  createSensitivityResults_relativeMagnitudes(betahat = p$estimate, sigma = p$covariance,
                                              numPrePeriods = sum(p$event_time < 0),
                                              numPostPeriods = sum(p$event_time >= 0),
                                              l_vec = l_vec, Mbarvec = mbar, alpha = alpha)
}

# Breakdown value: walk up the M-bar grid from 0 and stop at the first M-bar whose robust interval
# includes zero; the breakdown value is the last M-bar before it. NA = the interval includes zero already at 0,
# i.e. the effect is not significant even if parallel trends hold exactly.
breakdown_one <- function(outcome, target, alpha) {
  p <- pieces[[outcome]]
  l_vec <- matrix(post_targets[[target]], ncol = 1)
  original <- constructOriginalCS(betahat = p$estimate, sigma = p$covariance,
                                  numPrePeriods = sum(p$event_time < 0), numPostPeriods = sum(p$event_time >= 0),
                                  l_vec = l_vec, alpha = alpha)
  breakdown <- NA_real_
  for (mbar in seq(0, mbar_max, by = mbar_step)) {
    r <- robust_interval(p, l_vec, mbar, alpha)
    if (r$lb > 0 | r$ub < 0) breakdown <- mbar else break
  }
  tibble(outcome = outcome, target = target, target_label = target_labels[[target]],
         confidence_level = 1 - alpha,
         point_estimate = sum(post_targets[[target]] * p$estimate[p$event_time >= 0]),
         original_ci_low = as.numeric(original$lb), original_ci_high = as.numeric(original$ub),
         original_excludes_zero = as.numeric(original$lb) > 0 | as.numeric(original$ub) < 0,
         breakdown_mbar = breakdown, breakdown_at_grid_max = isTRUE(breakdown == mbar_max))
}
breakdown_values <- bind_rows(lapply(c(0.05, 0.10), function(alpha)
  bind_rows(lapply(names(pieces), function(o) bind_rows(lapply(names(post_targets), function(t)
    breakdown_one(o, t, alpha)))))))
write_csv(breakdown_values, "../results/tables/17_honestdid_breakdown_values.csv")
print(breakdown_values %>% mutate(across(where(is.numeric), ~round(.x, 2))), n = Inf, width = Inf)

# Robust 95% intervals for the average post-onset effect over M-bar = 0, 0.1, ..., 1, for the figure
figure_targets <- "average_t_to_t3"
sensitivity <- bind_rows(lapply(names(pieces), function(o) bind_rows(lapply(figure_targets, function(t) {
  p <- pieces[[o]]; l_vec <- matrix(post_targets[[t]], ncol = 1)
  original <- constructOriginalCS(betahat = p$estimate, sigma = p$covariance, numPrePeriods = sum(p$event_time < 0),
                                  numPostPeriods = sum(p$event_time >= 0), l_vec = l_vec)
  bind_rows(tibble(Mbar = NA_real_, lb = as.numeric(original$lb), ub = as.numeric(original$ub), interval = "Original (exact parallel trends)"),
            robust_interval(p, l_vec, seq(0, 1, by = 0.1), 0.05) %>%
              transmute(Mbar, lb, ub, interval = "Robust (relative magnitudes)")) %>%
    mutate(outcome = o, target = t, target_label = target_labels[[t]],
           point_estimate = sum(post_targets[[t]] * p$estimate[p$event_time >= 0]))
}))))
write_csv(sensitivity, "../results/tables/17_honestdid_relative_magnitudes.csv")

# Figure L1: original and robust 95% intervals for the average post-onset effect, by M-bar -----------------------------------------
outcome_labels <- c(dissemination       = "Dissemination\n(SPI Pillar 2)",
                    production          = "Production\n(SPI Pillar 4)",
                    infrastructure      = "Infrastructure\n(SPI Pillar 5)",
                    growth_vs_price_gap = "Growth minus price\nstatistics (Pillar 5 items)")
outcome_colours <- setNames(c("#af5265", "#7D7C84", "#567b81", "#f9b97f"), outcome_labels)
figure_data <- sensitivity %>%
  mutate(outcome = factor(outcome_labels[outcome], levels = outcome_labels),
         x_position = ifelse(is.na(Mbar), -0.2, Mbar),
         interval = factor(interval, levels = c("Original (exact parallel trends)", "Robust (relative magnitudes)")))
figure_l1 <- ggplot(figure_data, aes(x = x_position, ymin = lb, ymax = ub, colour = outcome, linetype = interval)) +
  geom_hline(yintercept = 0, colour = "grey40") +
  geom_vline(xintercept = -0.1, colour = "grey85") +
  geom_linerange(linewidth = 0.9) +
  geom_point(aes(y = point_estimate), data = figure_data %>% filter(is.na(Mbar)), size = 1.8, show.legend = FALSE) +
  facet_wrap(~ outcome, nrow = 1, scales = "free_y") +
  scale_colour_manual(values = outcome_colours, guide = "none") +
  scale_linetype_manual(values = c("solid", "solid"), guide = "none") +
  scale_x_continuous(breaks = c(-0.2, 0, 0.25, 0.5, 0.75, 1), labels = c("Original", "0", "0.25", "0.5", "0.75", "1")) +
  labs(x = expression("Largest allowed post-onset departure from parallel trends, relative to the largest pre-onset departure ("*bar(M)*")"),
       y = "Average change, onset year to three years after,\nrelative to the year before onset (points)") +
  theme_minimal(base_size = 11) +
  theme(panel.grid.minor = element_blank(), panel.grid.major.x = element_blank(),
        strip.text = element_text(size = 10, face = "bold"), plot.margin = margin(8, 12, 8, 8))
dir.create("../results/figures/appendix", showWarnings = FALSE, recursive = TRUE)
ggsave("../results/figures/appendix/figureL1_honestdid_sensitivity.png", figure_l1,
       width = 11, height = 4.2, dpi = 300, bg = "white")
