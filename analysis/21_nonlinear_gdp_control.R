# 21 Robustness: nonlinear GDP control (log GDP per capita squared added)
# Reviewer concern NONLINEARITY: the link between income and statistical capacity may not be a straight line,
# so a linear log GDP per capita control could leave part of the income effect in the democracy estimates.
# This file re-runs the main models with log GDP per capita SQUARED added as an extra control,
# measured at the same time as the existing GDP control. Everything else is the main specification.
#   (a) Estimations 1-3: local projections on the EIU 3-year change (t-3 to t), rises and falls split,
#       pillar score at t+h (h = 0-3), country and year fixed effects, country-clustered standard errors.
#       Controls at t-3: log GDP per capita, log GDP per capita squared, armed conflict.
#   (b) Estimations 7-9: Callaway & Sant'Anna on erosion onsets (event time -3 to +3), not-yet-eroding
#       countries as controls, universal base period, covariates from the year before onset:
#       log GDP per capita, log GDP per capita squared, armed conflict.
#   (c) The gap between growth and price statistics in Pillar 5 (file 08, Equation 4, Figure 4), same setup.
# Each model is run with and without the squared term, so the two columns differ only in that term.
# Run from analysis/:  Rscript 21_nonlinear_gdp_control.R

source("../data_processing/settings.R")
source("helpers.R")
suppressPackageStartupMessages(library(did))
panel <- load_analysis_panel() %>%
  mutate(log_gdppc_squared_t3 = log_gdppc_t3^2,
         log_gdppc_squared    = log_gdppc^2)

# Stars as in the paper tables: *p<0.05; **p<0.01; ***p<0.001
stars <- function(p) ifelse(is.na(p), "", ifelse(p < .001, "***", ifelse(p < .01, "**", ifelse(p < .05, "*", ""))))
dimension_labels <- c(dissemination = "Dissemination (SPI Pillar 2)",
                      production = "Production (SPI Pillar 4)",
                      infrastructure = "Infrastructure (SPI Pillar 5)",
                      growth_minus_price = "Growth minus price statistics (SPI Pillar 5 items)")

# ---- (a) Local projections, EIU 3-year change ----
gdp_specifications_lp <- list(
  "Linear GDP (main)"     = lp_controls,
  "Linear + squared GDP"  = c("log_gdppc_t3", "log_gdppc_squared_t3", "armed_conflict_t3"))

lp_results <- bind_rows(lapply(names(gdp_specifications_lp), function(spec) {
  run_lp_family(panel, rise = "eiu_rise_3yr", fall = "eiu_fall_3yr", controls = gdp_specifications_lp[[spec]]) %>%
    mutate(gdp_specification = spec, .before = 1)
}))

# Check: the linear column reproduces the main results (file 01) exactly.
main_lp <- read_csv("../results/tables/01_lp_eiu_estimates.csv", show_col_types = FALSE)
check <- lp_results %>% filter(gdp_specification == "Linear GDP (main)") %>%
  inner_join(main_lp, by = c("dimension", "horizon", "term"), suffix = c("", "_main"))
stopifnot(nrow(check) == nrow(main_lp), max(abs(check$estimate - check$estimate_main)) < 1e-8,
          all(check$n_obs == check$n_obs_main))
write_csv(lp_results, "../results/tables/21_lp_eiu_gdp_squared_estimates.csv")

# How strong is the curve itself? Coefficient on the squared term in each local projection.
squared_term <- bind_rows(lapply(names(pillars), function(dim) bind_rows(lapply(lp_horizons, function(h) {
  controls <- gdp_specifications_lp[["Linear + squared GDP"]]
  d <- lp_data(panel, pillars[[dim]], "eiu_rise_3yr", "eiu_fall_3yr", h, controls)
  m <- lm(make_lp_formula(controls), data = d)
  V <- vcovCL(m, cluster = d$country_code, type = "HC1")
  tibble(dimension = dim, horizon = h, squared_estimate = coef(m)["log_gdppc_squared_t3"],
         squared_std_error = sqrt(V["log_gdppc_squared_t3", "log_gdppc_squared_t3"])) %>%
    mutate(squared_p_value = 2 * pnorm(-abs(squared_estimate / squared_std_error)))
}))))
write_csv(squared_term, "../results/tables/21_lp_squared_term.csv")

# ---- (b) and (c) Callaway & Sant'Anna on erosion onsets ----
# The gap is the one in the paper (Equation 4, Figure 4): the two growth items (System of National Accounts
# version, national accounts base year) minus the consumer price index base year.
panel <- read_csv("../data/output_datasets/spi_subindicator_panel.csv", show_col_types = FALSE) %>%
  mutate(log_gdppc_squared = log_gdppc^2,
         growth_group           = (p5_01_national_accounts_sna + p5_02_national_accounts_base) / 2,
         price_group            = (p5_04_cpi_base_year + p5_05_household_consumption) / 2,
         price_group_no_coicop  = p5_04_cpi_base_year,
         gap_growth_minus_price           = growth_group - price_group,
         gap_growth_minus_price_no_coicop = growth_group - price_group_no_coicop)
gdp_specifications_cs <- list(
  "Linear GDP (main)"    = cs_controls,
  "Linear + squared GDP" = ~ log_gdppc + log_gdppc_squared + armed_conflict)

# Same sample rules as files 02 (pillars) and 08 (gap).
pillar_sample <- panel %>%
  filter(year >= first_spi_year, year <= last_spi_year, in_erosion_sample) %>%
  group_by(country_code) %>%
  filter(n() == last_spi_year - first_spi_year + 1,
         all(!is.na(p2_services) & !is.na(p4_sources) & !is.na(p5_infra)), all(!is.na(log_gdppc))) %>%
  ungroup() %>% mutate(country_id = as.integer(factor(country_code)))
gap_sample <- pillar_sample %>% group_by(country_code) %>%
  filter(all(!is.na(growth_group) & !is.na(price_group))) %>% ungroup() %>%
  mutate(country_id = as.integer(factor(country_code)))

fit_cs <- function(outcome, covariates, data) {
  att <- att_gt(yname = outcome, tname = "year", idname = "country_id", gname = "erosion_onset_year",
                xformla = covariates, data = data, control_group = "notyettreated", base_period = "universal",
                bstrap = TRUE, biters = bootstrap_draws, clustervars = "country_id", print_details = FALSE)
  f <- aggte(att, type = "dynamic", min_e = cs_min_event_time, max_e = cs_max_event_time,
             bstrap = TRUE, biters = bootstrap_draws, na.rm = TRUE)
  tibble(event_time = f$egt, estimate = f$att.egt, std_error = f$se.egt,
         average_post_onset = f$overall.att, average_post_onset_se = f$overall.se,
         n_countries = n_distinct(data$country_code),
         n_onsets = n_distinct(data$country_code[data$erosion_onset_year > 0]))
}
# Outcomes are fitted in the same order, after the same seed, as in files 02 and 08. Both columns come from this
# run, so they share the bootstrap setup; the point estimates of the linear column match files 02 and 08 exactly,
# while bootstrap standard errors can differ slightly from those files across package versions.
file_08_outcomes <- c("growth_group", "price_group", "price_group_no_coicop",
                      "gap_growth_minus_price", "gap_growth_minus_price_no_coicop")
cs_results <- bind_rows(lapply(names(gdp_specifications_cs), function(spec) {
  covariates <- gdp_specifications_cs[[spec]]
  set.seed(random_seed)
  pillar_fits <- bind_rows(lapply(names(pillars), function(dim)
    fit_cs(pillars[[dim]], covariates, pillar_sample) %>% mutate(dimension = dim, .before = 1)))
  set.seed(random_seed)
  gap_fits <- lapply(file_08_outcomes, function(v) fit_cs(v, covariates, gap_sample))
  bind_rows(pillar_fits, gap_fits[[5]] %>% mutate(dimension = "growth_minus_price", .before = 1)) %>%
    mutate(gdp_specification = spec, .before = 1)
})) %>% mutate(p_value = 2 * pnorm(-abs(estimate / std_error)))
cs_outcomes <- c(pillars, growth_minus_price = "gap_growth_minus_price_no_coicop")
write_csv(cs_results, "../results/tables/21_cs_erosion_gdp_squared_estimates.csv")

# Check: the linear column reproduces the point estimates of files 02 (pillars) and 08 (gap).
main_cs <- read_csv("../results/tables/02_cs_erosion_estimates.csv", show_col_types = FALSE)
cs_check <- cs_results %>% filter(gdp_specification == "Linear GDP (main)", dimension %in% names(pillars)) %>%
  inner_join(main_cs, by = c("dimension", "event_time"), suffix = c("", "_main"))
stopifnot(max(abs(cs_check$estimate - cs_check$estimate_main)) < 1e-8)
main_gap <- read_csv("../results/tables/08_cs_group_estimates.csv", show_col_types = FALSE) %>%
  filter(outcome == "gap_growth_minus_price_no_coicop")
gap_check <- cs_results %>% filter(gdp_specification == "Linear GDP (main)", dimension == "growth_minus_price") %>%
  inner_join(main_gap, by = "event_time", suffix = c("", "_main"))
stopifnot(max(abs(gap_check$estimate - gap_check$estimate_main)) < 1e-8)
cat("Largest standard-error difference from files 02/08:",
    max(abs(c(cs_check$std_error - cs_check$std_error_main, gap_check$std_error - gap_check$std_error_main)), na.rm = TRUE), "\n")

# ---- Appendix tables: rows = dimension (x direction), columns = linear vs linear + squared ----
lp_table <- lp_results %>%
  mutate(row_label = paste0(dimension_labels[dimension], ", ",
                            ifelse(term == "fall", "falls in democracy", "rises in democracy")),
         cell = sprintf("%.2f%s (%.2f)", estimate, stars(p_value), std_error)) %>%
  select(horizon, dimension, term, row_label, gdp_specification, cell) %>%
  pivot_wider(names_from = gdp_specification, values_from = cell) %>%
  arrange(horizon, factor(dimension, levels = names(pillars)), desc(term))
write_csv(lp_table, "../results/tables/21_lp_appendix_table.csv")
cs_table <- cs_results %>%
  mutate(row_label = dimension_labels[dimension],
         cell = sprintf("%.2f%s (%.2f)", estimate, stars(p_value), std_error)) %>%
  select(event_time, dimension, row_label, gdp_specification, cell) %>%
  pivot_wider(names_from = gdp_specification, values_from = cell) %>%
  arrange(event_time, factor(dimension, levels = names(cs_outcomes)))
write_csv(cs_table, "../results/tables/21_cs_appendix_table.csv")
observations <- bind_rows(
  lp_results %>% group_by(gdp_specification, horizon) %>%
    summarise(model = "local projections", min_obs = min(n_obs), max_obs = max(n_obs),
              countries = max(n_countries), .groups = "drop"),
  cs_results %>% distinct(gdp_specification, dimension, n_countries, n_onsets) %>%
    mutate(model = paste("Callaway & Sant'Anna,", dimension)))
write_csv(observations, "../results/tables/21_observations.csv")

options(width = 200)
print(as.data.frame(lp_table)); print(as.data.frame(squared_term %>% mutate(across(where(is.numeric), ~ round(.x, 3)))))
print(as.data.frame(cs_table)); print(as.data.frame(observations))
