# 11 Robustness: length of the democracy change window (2, 3 and 5 years)
# Re-runs estimations 1-3 (local projections on the EIU change, rises and falls split, horizons 0-3)
# with the change measured over 2 and 5 years instead of 3. Everything else is the main specification:
# pillar score at t+h, country and year fixed effects, country-clustered standard errors,
# log GDP per capita and armed conflict as controls. Controls are measured at the START of each change
# window (t-2, t-3 or t-5), so democracy cannot have moved them.
# The EIU index is annual from 2010, so even the 5-year change (2012 to 2017) exists for every
# estimation year; the estimation years (t = 2017-2023) are the same in all three columns.
# Run from analysis/:  Rscript 11_change_window_robustness.R

source("../data_processing/settings.R")
source("helpers.R")
panel <- load_analysis_panel()
change_windows <- c(2, 3, 5)

# Change in EIU from t-k to t, split into rises and falls (falls coded as the size of the fall, a positive number), and controls at t-k.
add_change_window <- function(panel, k) {
  earlier <- panel %>% transmute(country_code, year = year + k,
                                 eiu_score_k_earlier = eiu_score,
                                 log_gdppc_window_start = log_gdppc,
                                 armed_conflict_window_start = armed_conflict)
  panel %>%
    select(-any_of(c("eiu_score_k_earlier", "log_gdppc_window_start", "armed_conflict_window_start"))) %>%
    left_join(earlier, by = c("country_code", "year")) %>%
    mutate(eiu_change_window = eiu_score - eiu_score_k_earlier,
           eiu_rise_window = ifelse(is.na(eiu_change_window), NA,
                                    ifelse(eiu_change_window >= rise_fall_threshold_eiu & eiu_change_window > 0, eiu_change_window, 0)),
           eiu_fall_window = ifelse(is.na(eiu_change_window), NA,
                                    ifelse(eiu_change_window <= -rise_fall_threshold_eiu & eiu_change_window < 0, -eiu_change_window, 0)))
}
window_controls <- c("log_gdppc_window_start", "armed_conflict_window_start")

results <- bind_rows(lapply(change_windows, function(k) {
  run_lp_family(add_change_window(panel, k), rise = "eiu_rise_window", fall = "eiu_fall_window",
                controls = window_controls) %>%
    mutate(change_window_years = k, .before = 1)
}))

# Check: the 3-year column reproduces the main results (file 01) exactly.
main <- read_csv("../results/tables/01_lp_eiu_estimates.csv", show_col_types = FALSE)
check <- results %>% filter(change_window_years == 3) %>%
  inner_join(main, by = c("dimension", "horizon", "term"), suffix = c("", "_main"))
stopifnot(nrow(check) == nrow(main), max(abs(check$estimate - check$estimate_main)) < 1e-8,
          all(check$n_obs == check$n_obs_main))

write_csv(results, "../results/tables/11_change_window_estimates.csv")

# Size of the changes in each window (how many falls and rises the models see)
change_summary <- bind_rows(lapply(change_windows, function(k) {
  add_change_window(panel, k) %>% filter(year > first_spi_year, year <= last_spi_year, !is.na(eiu_change_window)) %>%
    summarise(change_window_years = k, country_years = n(),
              share_falls = mean(eiu_change_window < 0), share_rises = mean(eiu_change_window > 0),
              mean_absolute_change = mean(abs(eiu_change_window)),
              sd_change = sd(eiu_change_window))
}))
write_csv(change_summary, "../results/tables/11_change_window_summary.csv")
print(change_summary)

# Appendix table: rows = dimension x direction, columns = 2-, 3-, 5-year change, one panel per horizon.
stars <- function(p) ifelse(is.na(p), "", ifelse(p < .01, "***", ifelse(p < .05, "**", ifelse(p < .1, "*", ""))))
dimension_labels <- c(dissemination = "Dissemination (SPI Pillar 2)",
                      production = "Production (SPI Pillar 4)",
                      infrastructure = "Infrastructure (SPI Pillar 5)")
appendix_table <- results %>%
  mutate(row_label = paste0(dimension_labels[dimension], ", ",
                            ifelse(term == "fall", "falls in democracy", "rises in democracy")),
         cell = sprintf("%.2f%s (%.2f)", estimate, stars(p_value), std_error),
         column = paste0(change_window_years, "-year change")) %>%
  select(horizon, dimension, term, row_label, column, cell, n_obs) %>%
  arrange(horizon, factor(dimension, levels = names(pillars)), desc(term))
wide <- appendix_table %>% select(-n_obs) %>%
  pivot_wider(names_from = column, values_from = cell) %>%
  select(horizon, row_label, `2-year change`, `3-year change`, `5-year change`)
write_csv(wide, "../results/tables/11_change_window_appendix_table.csv")
obs <- appendix_table %>% group_by(horizon, column) %>%
  summarise(min_obs = min(n_obs), max_obs = max(n_obs), .groups = "drop")
write_csv(obs, "../results/tables/11_change_window_observations.csv")
print(as.data.frame(wide)); print(as.data.frame(obs))
