# Shared functions for analysis/01_lp_eiu.Rmd and analysis/03_lp_vdem.Rmd,
# so estimations 1-3 and 4-6 run the same code and differ only in the democracy measure.

suppressPackageStartupMessages({library(dplyr); library(readr); library(tidyr); library(sandwich); library(ggplot2)})

load_analysis_panel <- function() {
  read_csv("../data/output_datasets/analysis_panel.csv", show_col_types = FALSE)
}

# Local projection data for one pillar and one horizon h.
# Outcome: the pillar SCORE at t+h (level). Country fixed effects absorb each country's usual level.
# No lagged outcome as a control: with country fixed effects and only 4-7 years per country it would
# be biased (Nickell 1981). Sample kept to t >= 2017 so it matches the earlier runs.
# Regressors: rise and fall in democracy from t-3 to t, controls measured at t-3 (lp_controls in settings.R),
# country and year fixed effects.
# controls: names of the control columns (default lp_controls, measured at t-3). The change-window
# robustness check (file 11) passes controls measured at the start of its own window instead.
lp_data <- function(panel, pillar, rise, fall, h, controls = lp_controls) {
  y <- panel %>% select(country_code, year, value = all_of(pillar))
  panel %>%
    select(country_code, year, rise = all_of(rise), fall = all_of(fall), all_of(controls)) %>%
    left_join(y %>% transmute(country_code, year = year - h, y_lead = value), by = c("country_code", "year")) %>%
    left_join(y %>% transmute(country_code, year = year + 1, y_before = value), by = c("country_code", "year")) %>%
    mutate(outcome = y_lead) %>%
    filter(year - 1 >= first_spi_year, year + h <= last_spi_year) %>%
    filter(!is.na(outcome), !is.na(rise), !is.na(fall)) %>%
    filter(if_all(all_of(controls), ~ !is.na(.x)))
}

make_lp_formula <- function(controls = lp_controls)
  as.formula(paste("outcome ~ rise + fall +", paste(controls, collapse = " + "),
                   "+ factor(year) + factor(country_code)"))
lp_formula <- make_lp_formula()
# Same model without the country dummies; country effects are removed by demeaning within country
# (identical estimates, much faster; used inside the bootstrap).
lp_formula_within <- as.formula(paste("outcome ~ rise + fall +", paste(lp_controls, collapse = " + "),
                                      "+ factor(year)"))

# One local projection with country-clustered standard errors, plus the H4 test
# (does a 1-point fall move the pillar as much as a 1-point rise, in the opposite direction?).
lp_fit <- function(panel, pillar, rise, fall, h, controls = lp_controls) {
  d <- lp_data(panel, pillar, rise, fall, h, controls)
  if (n_distinct(d$year) < 2 || nrow(d) < 30) {   # too little data at this horizon to estimate
    return(tibble(horizon = h, term = c("rise", "fall"), estimate = NA_real_, std_error = NA_real_,
                  n_obs = nrow(d), n_countries = n_distinct(d$country_code),
                  years_of_change = if (nrow(d)) paste(range(d$year), collapse = "-") else "none",
                  asym_fall_plus_rise = NA_real_, asym_p_value = NA_real_,
                  ci_low = NA_real_, ci_high = NA_real_, p_value = NA_real_))
  }
  m <- lm(make_lp_formula(controls), data = d)
  V <- vcovCL(m, cluster = d$country_code, type = "HC1")
  b <- coef(m)
  # H4 (asymmetry). Falls are coded as the size of the fall, so a symmetric response means a 1-point fall moves
  # the pillar by the same amount in the opposite direction as a 1-point rise: b_fall = -b_rise.
  # The test statistic is therefore b_fall + b_rise (0 = symmetric).
  diff_fall_plus_rise <- b["fall"] + b["rise"]
  se_diff <- sqrt(V["fall", "fall"] + V["rise", "rise"] + 2 * V["fall", "rise"])
  tibble(horizon = h,
         term = c("rise", "fall"),
         estimate = b[c("rise", "fall")],
         std_error = sqrt(diag(V))[c("rise", "fall")],
         n_obs = nobs(m), n_countries = n_distinct(d$country_code),
         years_of_change = paste(range(d$year), collapse = "-"),
         asym_fall_plus_rise = diff_fall_plus_rise,
         asym_p_value = 2 * pnorm(-abs(diff_fall_plus_rise / se_diff))) %>%
    mutate(ci_low = estimate - 1.96 * std_error, ci_high = estimate + 1.96 * std_error,
           p_value = 2 * pnorm(-abs(estimate / std_error)))
}

run_lp_family <- function(panel, rise, fall, controls = lp_controls) {
  bind_rows(lapply(names(pillars), function(dim) {
    bind_rows(lapply(lp_horizons, function(h) lp_fit(panel, pillars[[dim]], rise, fall, h, controls))) %>%
      mutate(dimension = dim, pillar = pillars[[dim]], .before = 1)
  }))
}

# Tests of coefficient equality across dimensions (country-clustered pairs bootstrap):
# resample whole countries with replacement, re-fit all three pillars at every horizon,
# and record the gap between dissemination and each other dimension.
lp_equality_bootstrap <- function(panel, rise, fall, draws = bootstrap_draws, seed = random_seed) {
  set.seed(seed)
  datasets <- list()
  for (dim in names(pillars)) for (h in lp_horizons)
    datasets[[paste(dim, h)]] <- lp_data(panel, pillars[[dim]], rise, fall, h)
  countries <- unique(panel$country_code)
  # Country fixed effects by within-country demeaning. In a bootstrap draw, a country drawn twice
  # counts as two separate clusters, each with its own fixed effect (cluster_id).
  fit_coefs <- function(d, cluster_id = d$country_code) {
    X <- model.matrix(lp_formula_within, d)[, -1, drop = FALSE]
    y <- d$outcome
    Xw <- X - apply(X, 2, function(col) ave(col, cluster_id))
    yw <- y - ave(y, cluster_id)
    keep <- colSums(abs(Xw)) > 1e-10
    cf <- lm.fit(Xw[, keep, drop = FALSE], yw)$coefficients
    cf[c("rise", "fall")]
  }
  point <- sapply(datasets, fit_coefs)
  rows_by_country <- lapply(datasets, function(d) split(seq_len(nrow(d)), d$country_code))
  draws_list <- vector("list", draws)
  for (b in seq_len(draws)) {
    pick <- sample(countries, length(countries), replace = TRUE)
    draws_list[[b]] <- sapply(names(datasets), function(k) {
      d <- datasets[[k]]
      pieces <- rows_by_country[[k]][pick]
      idx <- unlist(pieces, use.names = FALSE)
      cluster_id <- rep(seq_along(pieces), lengths(pieces))
      dd <- d[idx, ]
      if (length(unique(dd$year)) < 2) return(c(rise = NA, fall = NA))
      tryCatch(fit_coefs(dd, cluster_id), error = function(e) c(rise = NA, fall = NA))
    })
  }
  out <- list()
  for (other in c("production", "infrastructure")) for (h in lp_horizons) for (term in c("fall", "rise")) {
    a <- paste("dissemination", h); o <- paste(other, h)
    gap_point <- point[term, a] - point[term, o]
    gap_draws <- sapply(draws_list, function(m) m[term, a] - m[term, o])
    gap_draws <- gap_draws[!is.na(gap_draws)]
    se <- sd(gap_draws)
    out[[length(out) + 1]] <- tibble(
      comparison = paste("dissemination vs", other), horizon = h, term = term,
      gap = gap_point,
      ci_low = unname(quantile(gap_draws, 0.025)), ci_high = unname(quantile(gap_draws, 0.975)),
      bootstrap_se = se, z_test_p_value = 2 * pnorm(-abs(gap_point / se)),
      ci_excludes_zero = ci_low > 0 | ci_high < 0, draws_used = length(gap_draws))
  }
  bind_rows(out)
}

plot_lp <- function(results, measure_label) {
  results %>%
    mutate(term = factor(term, levels = c("fall", "rise"),
                         labels = c("Falls in democracy", "Rises in democracy")),
           dimension = factor(dimension, levels = names(pillars))) %>%
    ggplot(aes(horizon, estimate, colour = dimension)) +
    geom_hline(yintercept = 0, colour = "grey50") +
    geom_pointrange(aes(ymin = ci_low, ymax = ci_high), position = position_dodge(width = 0.4)) +
    facet_wrap(~term) +
    labs(x = "Years after the 3-year change", y = "SPI pillar score per 1-point change in democracy",
         colour = NULL, title = paste("Local projections:", measure_label),
         caption = "Points = estimates; bars = 95% CIs (country-clustered). Falls are coded as the size\nof the fall, so a positive estimate on falls means the pillar goes up when democracy falls.") +
    theme_minimal(base_size = 11) + theme(legend.position = "bottom")
}
