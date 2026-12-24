# Side-by-side: previous run (log GDP per capita at t only in local projections; no covariates in
# Callaway & Sant'Anna) vs current run (controls measured before the change). Run from the repo root.
suppressPackageStartupMessages({library(dplyr); library(readr)})
old_dir <- "results/previous_run_gdp_at_t_only/tables"; new_dir <- "results/tables"
star <- function(p) ifelse(is.na(p), "", ifelse(p < .01, "***", ifelse(p < .05, "**", ifelse(p < .1, "*", ""))))
cell <- function(b, se, p) ifelse(is.na(b), "", sprintf("%.2f (%.2f)%s", b, se, star(p)))

lp <- bind_rows(lapply(c(EIU = "01_lp_eiu", Polyarchy = "03_lp_vdem"), function(f) {
  # The previous run coded falls as negative numbers; flip its fall estimates to the current coding
  # (falls = size of the fall, a positive number) so the two runs read the same way.
  o <- read_csv(file.path(old_dir, paste0(f, "_estimates.csv")), show_col_types = FALSE) %>%
    mutate(estimate = ifelse(term == "fall", -estimate, estimate))
  n <- read_csv(file.path(new_dir, paste0(f, "_estimates.csv")), show_col_types = FALSE)
  inner_join(o %>% transmute(dimension, horizon, term, before = cell(estimate, std_error, p_value)),
             n %>% transmute(dimension, horizon, term, with_controls = cell(estimate, std_error, p_value), n_obs_with_controls = n_obs),
             by = c("dimension", "horizon", "term")) %>% mutate(democracy = f)
}), .id = "measure")
cs_o <- read_csv(file.path(old_dir, "02_cs_erosion_estimates.csv"), show_col_types = FALSE)
cs_n <- read_csv(file.path(new_dir, "02_cs_erosion_estimates.csv"), show_col_types = FALSE)
cs <- inner_join(cs_o %>% transmute(dimension, event_time, before = cell(estimate, std_error, p_value)),
                 cs_n %>% transmute(dimension, event_time, with_controls = cell(estimate, std_error, p_value)),
                 by = c("dimension", "event_time"))
tests <- bind_rows(lapply(c(A = "01_lp_eiu_test_A", B = "03_lp_vdem_test_B", C = "02_cs_erosion_test_C"), function(f) {
  o <- read_csv(file.path(old_dir, paste0(f, "_equality.csv")), show_col_types = FALSE)
  if ("term" %in% names(o)) o <- o %>% mutate(gap = ifelse(term %in% "fall", -gap, gap))   # same flip as above
  n <- read_csv(file.path(new_dir, paste0(f, "_equality.csv")), show_col_types = FALSE)
  key <- intersect(c("comparison", "horizon", "event_time", "term"), names(o))
  inner_join(o %>% select(all_of(key), gap_before = gap, excludes_zero_before = ci_excludes_zero),
             n %>% select(all_of(key), gap_with_controls = gap, excludes_zero_with_controls = ci_excludes_zero), by = key)
}), .id = "test")
write_csv(lp, "results/tables/05_compare_controls_local_projections.csv")
write_csv(cs, "results/tables/05_compare_controls_cs_erosion.csv")
write_csv(tests, "results/tables/05_compare_controls_equality_tests.csv")
print(as.data.frame(lp %>% filter(term == "fall") %>% select(measure, dimension, horizon, before, with_controls, n_obs_with_controls)))
print(as.data.frame(lp %>% filter(term == "rise") %>% select(measure, dimension, horizon, before, with_controls)))
print(as.data.frame(cs))
print(as.data.frame(tests %>% filter(is.na(term) | term == "fall")))
