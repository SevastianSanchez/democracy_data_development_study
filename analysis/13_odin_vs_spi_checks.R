# 13 Checks on the ODIN result (file 12): why do ODIN and SPI disagree?
# Run from analysis/. Writes results/tables/13_*.csv and prints a summary.
#
# Checks
#  A. Round years only: Callaway & Sant'Anna on actual ODIN rounds (2016, 2017, 2018, 2020, 2022) with no
#     filled-in years. Time is counted in rounds; a country's onset round is the first round in or after its
#     onset year. Onsets after 2022 count as not yet eroding.
#  B. Same sample: the SPI growth-vs-price test (file 08) rerun on exactly the countries in the ODIN test.
#  C. Do the two sources measure the same thing? Within-country, within-year link between SPI items and ODIN
#     categories (both residualised on country and year fixed effects).
#  D. How noisy is each source? Share of country series that go up then down (or down then up) between
#     consecutive observations, ODIN categories vs SPI items.
#  E. Drop one eroding country at a time (ODIN gap, carry-forward and main versions).
#  F. Confounders: ODIN gap with no covariates, and with the controls in the year before onset (main).
#  G. Filled-in base years: with averaging, the year before a 2020 or 2022 onset averages in the onset-year
#     round, so post-onset information leaks into the base year. Count how many onsets this affects.

source("../data_processing/settings.R")
source("helpers.R")
suppressPackageStartupMessages(library(did))
odin <- read_csv("../data/output_datasets/odin_category_panel.csv", show_col_types = FALSE)
spi  <- read_csv("../data/output_datasets/spi_subindicator_panel.csv", show_col_types = FALSE) %>%
  mutate(growth_group = (p5_01_national_accounts_sna + p5_02_national_accounts_base) / 2,
         price_group  = (p5_04_cpi_base_year + p5_05_household_consumption) / 2,
         price_group_no_coicop = p5_04_cpi_base_year) %>%
  select(country_code, year, growth_group, price_group, price_group_no_coicop,
         p5_01_national_accounts_sna, p5_02_national_accounts_base, p5_04_cpi_base_year, p5_05_household_consumption,
         p2_d22_openness)
panel <- odin %>% left_join(spi, by = c("country_code", "year")) %>%
  mutate(gap_spi_growth_minus_price = growth_group - price_group,
         gap_spi_growth_minus_cpi   = growth_group - price_group_no_coicop)

cs_one <- function(data, yname, xformla = cs_controls, bstrap = TRUE, gname = "erosion_onset_year",
                   tname = "year", min_e = cs_min_event_time, max_e = cs_max_event_time) {
  att <- att_gt(yname = yname, tname = tname, idname = "country_id", gname = gname, xformla = xformla, data = data,
                control_group = "notyettreated", base_period = "universal", bstrap = bstrap,
                biters = bootstrap_draws, clustervars = "country_id", print_details = FALSE)
  agg <- aggte(att, type = "dynamic", min_e = min_e, max_e = max_e, bstrap = bstrap, biters = bootstrap_draws, na.rm = TRUE)
  tibble(event_time = agg$egt, estimate = agg$att.egt, std_error = agg$se.egt) %>%
    mutate(p_value = 2 * pnorm(-abs(estimate / std_error)))
}

# Sample used in file 12 (main version): file 08 rules + both ODIN categories present every year.
odin_sample <- function(na_var, pi_var) {
  panel %>% filter(year >= first_spi_year, year <= last_spi_year, in_erosion_sample) %>%
    group_by(country_code) %>%
    filter(n() == last_spi_year - first_spi_year + 1,
           all(!is.na(p2_services) & !is.na(p4_sources) & !is.na(p5_infra)), all(!is.na(log_gdppc)),
           all(!is.na(.data[[na_var]]) & !is.na(.data[[pi_var]]))) %>%
    ungroup() %>% mutate(country_id = as.integer(factor(country_code)))
}
s_main <- odin_sample("national_accounts_score", "price_indexes_score")
s_cf   <- odin_sample("national_accounts_score_cf", "price_indexes_score_cf")

# ---- A. Round years only ---------------------------------------------------------------------------
rounds <- c(2016, 2017, 2018, 2020, 2022)
round_panel <- panel %>% filter(year %in% rounds, in_erosion_sample) %>%
  mutate(round_index = match(year, rounds)) %>%
  group_by(country_code) %>%
  filter(n() == length(rounds), all(!is.na(national_accounts_score)), all(!is.na(price_indexes_score)),
         all(!is.na(log_gdppc))) %>%
  mutate(onset_round = ifelse(first(erosion_onset_year) == 0 | first(erosion_onset_year) > max(rounds), 0,
                              match(TRUE, rounds >= first(erosion_onset_year)))) %>%
  ungroup() %>% mutate(country_id = as.integer(factor(country_code)))
set.seed(random_seed)
check_a <- bind_rows(lapply(c(national_accounts = "national_accounts_score", price_indexes = "price_indexes_score",
                              gap = "gap_score"), function(v)
  cs_one(round_panel, v, gname = "onset_round", tname = "round_index", min_e = -3, max_e = 3) %>% mutate(outcome = v)))
check_a <- check_a %>% mutate(n_countries = n_distinct(round_panel$country_code),
                              n_onsets = n_distinct(round_panel$country_code[round_panel$onset_round > 0]))
write_csv(check_a, "../results/tables/13_a_round_years_only_cs.csv")

# ---- B. SPI growth-vs-price test on the ODIN sample ---------------------------------------------------
set.seed(random_seed)
check_b <- bind_rows(
  lapply(c("growth_group", "price_group", "price_group_no_coicop", "gap_spi_growth_minus_price", "gap_spi_growth_minus_cpi"),
         function(v) cs_one(s_main %>% group_by(country_code) %>% filter(all(!is.na(growth_group) & !is.na(price_group))) %>%
                              ungroup() %>% mutate(country_id = as.integer(factor(country_code))), v) %>%
           mutate(outcome = v, sample = "ODIN sample (file 12)")))
b_n <- s_main %>% group_by(country_code) %>% filter(all(!is.na(growth_group) & !is.na(price_group))) %>% ungroup()
check_b <- check_b %>% mutate(n_countries = n_distinct(b_n$country_code),
                              n_onsets = n_distinct(b_n$country_code[b_n$erosion_onset_year > 0]))
write_csv(check_b, "../results/tables/13_b_spi_on_odin_sample_cs.csv")
dropped_from_08 <- read_csv("../results/tables/08_cs_group_estimates.csv", show_col_types = FALSE)

# ---- C. Within-country link between the sources ---------------------------------------------------------
resid_fe <- function(d, v) {
  d <- d %>% filter(!is.na(.data[[v]]))
  d[[paste0(v, "_r")]] <- resid(lm(as.formula(paste(v, "~ factor(country_code) + factor(year)")), data = d))
  d %>% select(country_code, year, all_of(paste0(v, "_r")))
}
link_pairs <- list(
  c("growth_group", "national_accounts_score_round_only"),
  c("p5_01_national_accounts_sna", "national_accounts_score_round_only"),
  c("p5_02_national_accounts_base", "national_accounts_score_round_only"),
  c("price_group_no_coicop", "price_indexes_score_round_only"),
  c("gap_spi_growth_minus_cpi", "gap_score_round_only"),
  c("p2_d22_openness", "national_accounts_openness_round_only"))
panel_window <- panel %>% filter(year %in% rounds) %>%
  mutate(national_accounts_openness_round_only = national_accounts_openness)
check_c <- bind_rows(lapply(link_pairs, function(p) {
  d <- panel_window %>% filter(!is.na(.data[[p[1]]]), !is.na(.data[[p[2]]]))
  r <- inner_join(resid_fe(d, p[1]), resid_fe(d, p[2]), by = c("country_code", "year"))
  raw_cor <- cor(d[[p[1]]], d[[p[2]]])
  tibble(spi_variable = p[1], odin_variable = p[2], n_country_rounds = nrow(r),
         raw_correlation = raw_cor,
         within_correlation = cor(r[[3]], r[[4]]))
}))
write_csv(check_c, "../results/tables/13_c_spi_odin_link.csv")

# ---- D. Bounce-backs ---------------------------------------------------------------------------------
bounce_share <- function(d, v, years) {
  d %>% filter(year %in% years, !is.na(.data[[v]])) %>% arrange(country_code, year) %>%
    group_by(country_code) %>% filter(n() >= 3) %>%
    summarise(changes = sum(diff(.data[[v]]) != 0),
              bounce = any(sapply(seq_len(max(n() - 2, 0)), function(i) {
                a <- diff(.data[[v]])[i]; b <- diff(.data[[v]])[i + 1]; a * b < 0 })), .groups = "drop") %>%
    summarise(variable = v, series = n(), share_ever_changing = mean(changes > 0), share_with_bounce = mean(bounce))
}
check_d <- bind_rows(
  bounce_share(panel, "national_accounts_score", rounds),
  bounce_share(panel, "price_indexes_score", rounds),
  bounce_share(panel, "national_accounts_coverage", rounds),
  bounce_share(panel, "price_indexes_coverage", rounds),
  bounce_share(panel, "p5_01_national_accounts_sna", rounds),
  bounce_share(panel, "p5_02_national_accounts_base", rounds),
  bounce_share(panel, "p5_04_cpi_base_year", rounds)) %>%
  mutate(source = ifelse(grepl("^p5", variable), "SPI item (same years as ODIN rounds)", "ODIN category"))
write_csv(check_d, "../results/tables/13_d_bounce_backs.csv")

# ---- E. Drop one eroding country at a time -------------------------------------------------------------
loo <- function(sample, yname) {
  treated <- unique(sample$country_code[sample$erosion_onset_year > 0])
  bind_rows(lapply(treated, function(cc) {
    d <- sample %>% filter(country_code != cc) %>% mutate(country_id = as.integer(factor(country_code)))
    cs_one(d, yname, bstrap = FALSE) %>% filter(event_time %in% 0:2) %>% mutate(dropped = cc)
  }))
}
check_e <- bind_rows(loo(s_main, "gap_score") %>% mutate(version = "main_interpolated"),
                     loo(s_cf, "gap_score_cf") %>% mutate(version = "carry_forward"))
write_csv(check_e, "../results/tables/13_e_drop_one_country.csv")

# ---- F. Confounders: no covariates ---------------------------------------------------------------------
set.seed(random_seed)
check_f <- bind_rows(
  cs_one(s_main, "gap_score", xformla = ~1) %>% mutate(version = "main_interpolated", covariates = "none"),
  cs_one(s_main, "gap_score") %>% mutate(version = "main_interpolated", covariates = "log GDP pc + armed conflict"),
  cs_one(s_cf, "gap_score_cf", xformla = ~1) %>% mutate(version = "carry_forward", covariates = "none"),
  cs_one(s_cf, "gap_score_cf") %>% mutate(version = "carry_forward", covariates = "log GDP pc + armed conflict"),
  cs_one(s_main, "national_accounts_score", xformla = ~1) %>% mutate(version = "main_interpolated NA only", covariates = "none"))
write_csv(check_f, "../results/tables/13_f_covariates.csv")

# ---- G. Onsets whose base year is a filled-in year --------------------------------------------------------
check_g <- s_main %>% filter(erosion_onset_year > 0) %>% distinct(country_code, erosion_onset_year) %>%
  mutate(base_year = erosion_onset_year - 1, base_year_filled_in = base_year %in% c(2019, 2021, 2023))
write_csv(check_g, "../results/tables/13_g_base_year_filled_in.csv")

cat("done\n")
