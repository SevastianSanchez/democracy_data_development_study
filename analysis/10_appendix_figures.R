# 10 Appendix figures for the research note ("Redirected, Not Reduced")
# Descriptive only: no models. Six figures, one shared style.
# Run from the repository root:  Rscript analysis/10_appendix_figures.R
# Inputs : data/output_datasets/spi_subindicator_panel.csv (built by data_processing/build_spi_subindicator_panel.R)
# Outputs: results/figures/appendix/A1-A6 (.png) and results/tables/10_appendix_figure_data.csv
#
# Style follows Sevastian's Data Viz class (QMSS Spring 2025): his custom palette
# c("#7D7C84", "#af5265", "#f9b97f", "#d3d3d3", "#567b81"), theme_minimal, Tufte-style
# minimal ink (no minor grid lines, direct labels instead of legends where possible).

suppressPackageStartupMessages({
  library(dplyr); library(tidyr); library(readr); library(ggplot2)
  library(ggrepel); library(scales)
})
source("data_processing/settings.R")

# ---- Sankey helper ------------------------------------------------------------
# Draws the flows and boxes of a Sankey (alluvial) chart with plain ggplot2 polygons, so the
# figure does not depend on a particular ggalluvial / ggplot2 version.
# data: one row per unit (country) per axis, with columns axis (ordered factor), stratum (ordered
# factor; first level drawn at the bottom), id (country) and colour_by (what flows are coloured by).
sankey_layout <- function(data, box_width = 0.25, gap = 2) {
  data <- data %>% mutate(axis_pos = as.integer(axis))
  boxes <- data %>% count(axis, axis_pos, stratum, .drop = FALSE) %>%
    group_by(axis_pos) %>% arrange(stratum, .by_group = TRUE) %>%
    mutate(ymax = cumsum(n) + gap * (row_number() - 1), ymin = ymax - n) %>% ungroup() %>%
    filter(n > 0)
  sigmoid <- function(t) (1 - cos(pi * t)) / 2
  flows <- list()
  for (a in seq_len(max(data$axis_pos) - 1)) {
    pairs <- data %>% filter(axis_pos %in% c(a, a + 1)) %>%
      select(id, axis_pos, stratum, colour_by) %>%
      tidyr::pivot_wider(id_cols = c(id), names_from = axis_pos, values_from = c(stratum, colour_by)) %>%
      rename(left = !!paste0("stratum_", a), right = !!paste0("stratum_", a + 1), colour_by = !!paste0("colour_by_", a)) %>%
      filter(!is.na(left), !is.na(right)) %>%
      count(left, right, colour_by, name = "n")
    left_box  <- boxes %>% filter(axis_pos == a)     %>% select(left = stratum, left_base = ymin)
    right_box <- boxes %>% filter(axis_pos == a + 1) %>% select(right = stratum, right_base = ymin)
    pairs <- pairs %>%
      left_join(left_box, by = "left") %>% left_join(right_box, by = "right") %>%
      arrange(left, right) %>% group_by(left) %>%
      mutate(l_top = left_base + cumsum(n), l_bot = l_top - n) %>% ungroup() %>%
      arrange(right, left) %>% group_by(right) %>%
      mutate(r_top = right_base + cumsum(n), r_bot = r_top - n) %>% ungroup() %>%
      mutate(flow_id = paste(a, row_number()))
    t <- seq(0, 1, length.out = 40)
    x0 <- a + box_width / 2; x1 <- a + 1 - box_width / 2
    flows[[a]] <- pairs %>% rowwise() %>%
      reframe(flow_id, colour_by, n,
              x = c(x0 + (x1 - x0) * t, rev(x0 + (x1 - x0) * t)),
              y = c(l_top + (r_top - l_top) * sigmoid(t), rev(l_bot + (r_bot - l_bot) * sigmoid(t))))
  }
  list(boxes = boxes %>% mutate(xmin = axis_pos - box_width / 2, xmax = axis_pos + box_width / 2),
       flows = bind_rows(flows))
}

out_dir <- "results/figures/appendix"
dir.create(out_dir, showWarnings = FALSE, recursive = TRUE)

# ---- Style ------------------------------------------------------------------
col_grey       <- "#7D7C84"
col_red        <- "#af5265"   # eroding countries / price statistics
col_orange     <- "#f9b97f"
col_light_grey <- "#d3d3d3"
col_teal       <- "#567b81"   # non-eroding countries / growth statistics

theme_note <- function(base_size = 11) {
  theme_minimal(base_size = base_size) +
    theme(panel.grid.minor   = element_blank(),
          panel.grid.major.x = element_blank(),
          plot.title         = element_text(face = "bold", size = base_size + 2),
          plot.subtitle      = element_text(colour = col_grey),
          plot.caption       = element_text(colour = col_grey, hjust = 0, size = base_size - 2),
          strip.text         = element_text(face = "bold", hjust = 0),
          legend.position    = "top",
          legend.justification = "left",
          plot.title.position  = "plot",
          plot.caption.position = "plot")
}
save_fig <- function(plot, name, width, height) {
  ggsave(file.path(out_dir, paste0(name, ".png")), plot, width = width, height = height, dpi = 300, bg = "white")
}
wrap <- function(text, width = 150) stringr::str_wrap(text, width)
source_note <- "Source: World Bank Statistical Performance Indicators (SPI); V-Dem Episodes of Regime Transformation."

# ---- Data: same sample rule as the erosion models (file 02) -----------------
panel <- read_csv("data/output_datasets/spi_subindicator_panel.csv", show_col_types = FALSE) %>%
  filter(year >= first_spi_year, year <= last_spi_year) %>%
  mutate(growth_group = (p5_01_national_accounts_sna + p5_02_national_accounts_base) / 2,
         gap_growth_minus_price = growth_group - p5_04_cpi_base_year)

erosion_sample <- panel %>%
  filter(in_erosion_sample) %>%
  group_by(country_code) %>%
  filter(n() == last_spi_year - first_spi_year + 1,
         all(!is.na(p2_services) & !is.na(p4_sources) & !is.na(p5_infra)),
         all(!is.na(log_gdppc))) %>%
  ungroup() %>%
  mutate(group = if_else(erosion_onset_year > 0, "Eroding countries", "Non-eroding countries"),
         event_time = if_else(erosion_onset_year > 0, year - erosion_onset_year, NA_real_))

n_countries <- n_distinct(erosion_sample$country_code)
n_eroding   <- n_distinct(erosion_sample$country_code[erosion_sample$erosion_onset_year > 0])
cat(n_countries, "countries,", n_eroding, "with an erosion onset\n")

# ============================================================================
# A1. Slope chart: average scores in 2016 vs 2023, eroding vs non-eroding
# ============================================================================
slope_vars <- c(spi_comp                     = "Overall SPI",
                p2_services                  = "Dissemination (Pillar 2)",
                p4_sources                   = "Data sources (Pillar 4)",
                p5_infra                     = "Infrastructure (Pillar 5)",
                growth_group                 = "Growth statistics (national accounts)",
                p5_04_cpi_base_year          = "CPI base year",
                p2_d24_microdata_catalog     = "Online microdata catalog")
slope_colours <- c("Overall SPI" = "black",
                   "Dissemination (Pillar 2)" = col_grey,
                   "Data sources (Pillar 4)" = col_grey,
                   "Infrastructure (Pillar 5)" = col_grey,
                   "Growth statistics (national accounts)" = col_teal,
                   "CPI base year" = col_red,
                   "Online microdata catalog" = col_orange)

slope_data <- erosion_sample %>%
  filter(year %in% c(first_spi_year, last_spi_year)) %>%
  pivot_longer(all_of(names(slope_vars)), names_to = "variable", values_to = "score") %>%
  group_by(group, year, variable) %>%
  summarise(score = mean(score, na.rm = TRUE), .groups = "drop") %>%
  mutate(indicator = factor(slope_vars[variable], levels = slope_vars),
         label = paste0(indicator, "  ", round(score)))

a1 <- ggplot(slope_data, aes(year, score, group = indicator, colour = indicator)) +
  geom_vline(xintercept = c(first_spi_year, last_spi_year), colour = col_light_grey) +
  geom_line(linewidth = 0.8) +
  geom_point(size = 2) +
  geom_text_repel(data = filter(slope_data, year == first_spi_year), aes(label = paste0(indicator, " ", round(score))),
                  hjust = 1, direction = "y", nudge_x = -0.4, segment.colour = col_light_grey,
                  size = 3, min.segment.length = 0, seed = 1) +
  geom_text_repel(data = filter(slope_data, year == last_spi_year), aes(label = round(score)),
                  hjust = 0, direction = "y", nudge_x = 0.3, segment.colour = col_light_grey,
                  size = 3, fontface = "bold", min.segment.length = 0, seed = 1) +
  facet_wrap(~ group) +
  scale_colour_manual(values = slope_colours, guide = "none") +
  scale_x_continuous(breaks = c(first_spi_year, last_spi_year), expand = expansion(add = c(6.5, 1.2))) +
  scale_y_continuous(limits = c(38, 92)) +
  labs(title = "Where democracy eroded, growth statistics climbed while microdata and CPI base years lagged",
       subtitle = paste0("Average score (0 to 100), 2016 and 2023. ", n_eroding, " countries with an erosion onset in 2017-2023 and ",
                         n_countries - n_eroding, " without."),
       x = NULL, y = NULL, caption = source_note) +
  theme_note() +
  theme(panel.grid.major.y = element_blank(), axis.text.y = element_blank())
save_fig(a1, "A1_slope_2016_vs_2023", 11, 5.5)

# ============================================================================
# A2. Spaghetti plot: each eroding country's path around onset
# ============================================================================
spaghetti_vars <- c(p5_infra = "Infrastructure (Pillar 5)",
                    p2_services = "Dissemination (Pillar 2)",
                    gap_growth_minus_price = "Growth minus CPI base year")
# Each country's score minus the average of non-eroding countries in the same year, so the
# general upward trend in the SPI (2016-2023) does not show up as a response to onset.
non_eroding_year_means <- erosion_sample %>%
  filter(erosion_onset_year == 0) %>%
  pivot_longer(all_of(names(spaghetti_vars)), names_to = "variable", values_to = "score") %>%
  group_by(year, variable) %>% summarise(non_eroding_mean = mean(score, na.rm = TRUE), .groups = "drop")
spaghetti_data <- erosion_sample %>%
  filter(!is.na(event_time), event_time >= cs_min_event_time, event_time <= cs_max_event_time) %>%
  pivot_longer(all_of(names(spaghetti_vars)), names_to = "variable", values_to = "score") %>%
  left_join(non_eroding_year_means, by = c("year", "variable")) %>%
  mutate(score_vs_non_eroding = score - non_eroding_mean) %>%
  group_by(country_code, variable) %>%
  mutate(change_since_year_before = score_vs_non_eroding - score_vs_non_eroding[event_time == -1]) %>%
  ungroup() %>%
  mutate(outcome = factor(spaghetti_vars[variable], levels = spaghetti_vars))
spaghetti_mean <- spaghetti_data %>%
  group_by(outcome, event_time) %>%
  summarise(change_since_year_before = mean(change_since_year_before, na.rm = TRUE), countries = n(), .groups = "drop")

a2 <- ggplot(spaghetti_data, aes(event_time, change_since_year_before)) +
  geom_hline(yintercept = 0, colour = col_grey, linewidth = 0.3) +
  geom_vline(xintercept = 0, colour = col_grey, linetype = "dashed", linewidth = 0.3) +
  geom_line(aes(group = country_code), colour = col_grey, alpha = 0.35, linewidth = 0.4) +
  geom_line(data = spaghetti_mean, colour = col_red, linewidth = 1.3) +
  geom_point(data = spaghetti_mean, colour = col_red, size = 2) +
  facet_wrap(~ outcome, scales = "free_y") +
  scale_x_continuous(breaks = cs_min_event_time:cs_max_event_time) +
  labs(title = "Country paths around the onset of democratic erosion",
       subtitle = wrap("Change in score since the year before onset, net of the average change in non-eroding countries over the same years. Grey: one line per eroding country. Red: average.", 140),
       x = "Years since erosion onset", y = "Change (points)",
       caption = wrap(paste0(source_note, " Raw country data, no controls. Onsets fall in 2017-2023, so most countries are observed for only part of the window."), 160)) +
  theme_note()
save_fig(a2, "A2_spaghetti_around_onset", 11, 4.6)

# ============================================================================
# A3. Sankey (alluvial): EIU regime type in 2016, 2019 and 2023, all countries
# ============================================================================
eiu_regime <- function(score) {
  cut(score, breaks = c(-Inf, 4, 6, 8, Inf), right = TRUE,
      labels = c("Authoritarian", "Hybrid regime", "Flawed democracy", "Full democracy"))
}
regime_colours <- c("Full democracy" = col_teal, "Flawed democracy" = "#9bb5b9",
                    "Hybrid regime" = col_orange, "Authoritarian" = col_red)
regime_years <- c(2016, 2019, 2023)
regime_data <- panel %>%
  filter(year %in% regime_years, !is.na(eiu_score)) %>%
  group_by(country_code) %>% filter(n() == length(regime_years)) %>% ungroup() %>%
  mutate(regime = factor(eiu_regime(eiu_score), levels = rev(names(regime_colours)))) %>%
  group_by(country_code) %>% mutate(regime_2016 = regime[year == 2016]) %>% ungroup()
n_regime <- n_distinct(regime_data$country_code)
regime_moved <- regime_data %>% group_by(country_code) %>%
  summarise(moved = regime[year == 2023] != regime[year == 2016], down = as.integer(regime[year == 2023]) < as.integer(regime[year == 2016]))

regime_sankey <- sankey_layout(regime_data %>% transmute(axis = factor(year), stratum = regime, id = country_code,
                                                         colour_by = regime_2016), box_width = 0.3)
a3 <- ggplot() +
  geom_polygon(data = regime_sankey$flows, aes(x, y, group = flow_id, fill = colour_by), alpha = 0.45) +
  geom_rect(data = regime_sankey$boxes, aes(xmin = xmin, xmax = xmax, ymin = ymin, ymax = ymax, fill = stratum)) +
  geom_text(data = regime_sankey$boxes, aes((xmin + xmax) / 2, (ymin + ymax) / 2, label = paste0(stratum, "\n", n)),
            size = 2.7, colour = "white", fontface = "bold", lineheight = 0.9) +
  scale_fill_manual(values = regime_colours, guide = "none") +
  scale_x_continuous(breaks = seq_along(regime_years), labels = regime_years) +
  labs(title = "Most countries stay in their regime category; moves are mostly downward",
       subtitle = wrap(paste0("EIU Democracy Index regime type, ", n_regime, " countries. Flows are coloured by the 2016 category. ",
                         sum(regime_moved$moved), " countries changed category between 2016 and 2023, ",
                         sum(regime_moved$down), " of them downward."), 120),
       x = NULL, y = NULL,
       caption = wrap("Source: Economist Intelligence Unit Democracy Index. Categories use the EIU cut-offs: above 8 full democracy, above 6 flawed, above 4 hybrid, 4 or below authoritarian.", 130)) +
  theme_note() + theme(panel.grid = element_blank(), axis.text.y = element_blank())
save_fig(a3, "A3_sankey_regime_types", 9, 6)

# ============================================================================
# A4. Sankey (alluvial): item scores before and after onset, eroding countries
# ============================================================================
status_labels <- c("0" = "Not met (0)", "50" = "Partly met (0.5)", "100" = "Fully met (1)")
status_colours <- c("Fully met (1)" = col_teal, "Partly met (0.5)" = col_light_grey, "Not met (0)" = col_red)
item_vars <- c(p5_02_national_accounts_base = "National accounts base year",
               p5_04_cpi_base_year          = "CPI base year")
item_flow_data <- erosion_sample %>%
  filter(erosion_onset_year > 0, erosion_onset_year + 2 <= last_spi_year, event_time %in% c(-1, 2)) %>%
  pivot_longer(all_of(names(item_vars)), names_to = "variable", values_to = "score") %>%
  mutate(item = factor(item_vars[variable], levels = item_vars),
         when = factor(if_else(event_time == -1, "Year before onset", "Two years after onset"),
                       levels = c("Year before onset", "Two years after onset")),
         status = factor(status_labels[as.character(score)], levels = rev(status_labels))) %>%
  group_by(country_code, item) %>% mutate(status_before = status[event_time == -1]) %>% ungroup()
n_flow <- n_distinct(item_flow_data$country_code)

item_sankeys <- lapply(levels(item_flow_data$item), function(this_item) {
  layout <- sankey_layout(item_flow_data %>% filter(item == this_item) %>%
                            transmute(axis = when, stratum = status, id = country_code, colour_by = status_before),
                          box_width = 0.35, gap = 0.6)
  lapply(layout, function(d) mutate(d, item = factor(this_item, levels = levels(item_flow_data$item))))
})
item_flows <- bind_rows(lapply(item_sankeys, `[[`, "flows"))
item_boxes <- bind_rows(lapply(item_sankeys, `[[`, "boxes"))
a4 <- ggplot() +
  geom_polygon(data = item_flows, aes(x, y, group = flow_id, fill = colour_by), alpha = 0.45) +
  geom_rect(data = item_boxes, aes(xmin = xmin, xmax = xmax, ymin = ymin, ymax = ymax, fill = stratum)) +
  geom_text(data = item_boxes, aes((xmin + xmax) / 2, (ymin + ymax) / 2, label = paste0(stratum, "\n", n)),
            size = 2.7, fontface = "bold", lineheight = 0.9) +
  facet_wrap(~ item) +
  scale_fill_manual(values = status_colours, guide = "none") +
  scale_x_continuous(breaks = 1:2, labels = levels(item_flow_data$when), expand = expansion(add = 0.3)) +
  labs(title = "National accounts were rebased; consumer price indexes went out of date",
       subtitle = wrap(paste0("SPI item score for the ", n_flow, " eroding countries with onsets in 2017-2021 (two years after onset observed). ",
                         "Flows are coloured by the score before onset."), 130),
       x = NULL, y = NULL,
       caption = wrap(paste0(source_note, " An item is scored 1 if the base year meets the SPI's recency standard, 0.5 if partly, 0 if not."), 140)) +
  theme_note() + theme(panel.grid = element_blank(), axis.text.y = element_blank())
save_fig(a4, "A4_sankey_base_years_around_onset", 10, 5.5)

# ============================================================================
# A5. Bar chart: change 2016-2023 in each infrastructure item and the microdata item
# ============================================================================
bar_vars <- c(p5_01_national_accounts_sna   = "System of National Accounts in use",
              p5_02_national_accounts_base  = "National accounts base year",
              p5_03_industry_classification = "Industry classification",
              p5_04_cpi_base_year           = "CPI base year",
              p5_05_household_consumption   = "Household consumption classification (COICOP)",
              p5_06_employment_status       = "Employment status classification",
              p5_07_government_finance      = "Government finance statistics",
              p5_08_financial_soundness     = "Financial soundness indicators",
              p5_09_monetary_financial      = "Monetary and financial statistics",
              p5_10_business_process_gsbpm  = "Statistical business process model (GSBPM)",
              p2_d24_microdata_catalog      = "Online microdata catalog (dissemination)")
bar_data <- erosion_sample %>%
  filter(year %in% c(first_spi_year, last_spi_year)) %>%
  pivot_longer(all_of(names(bar_vars)), names_to = "variable", values_to = "score") %>%
  group_by(group, variable, year) %>% summarise(score = mean(score, na.rm = TRUE), .groups = "drop") %>%
  pivot_wider(names_from = year, values_from = score, names_prefix = "y") %>%
  mutate(change = .data[[paste0("y", last_spi_year)]] - .data[[paste0("y", first_spi_year)]],
         item = bar_vars[variable])
item_order <- bar_data %>% filter(group == "Eroding countries") %>% arrange(change) %>% pull(item)
bar_data <- bar_data %>% mutate(item = factor(item, levels = item_order))

a5 <- ggplot(bar_data, aes(change, item, fill = group)) +
  geom_vline(xintercept = 0, colour = col_grey, linewidth = 0.3) +
  geom_col(position = position_dodge(width = 0.75), width = 0.7) +
  geom_text(aes(label = sprintf("%+.0f", change), hjust = if_else(change >= 0, -0.2, 1.2)),
            position = position_dodge(width = 0.75), size = 2.6, colour = col_grey) +
  scale_fill_manual(values = c("Eroding countries" = col_red, "Non-eroding countries" = col_teal), name = NULL) +
  scale_x_continuous(expand = expansion(mult = 0.12)) +
  labs(title = "Which items moved, 2016 to 2023",
       subtitle = "Change in the average item score (0 to 100 points). Items sorted by the change in eroding countries.",
       x = "Change in average score (points)", y = NULL,
       caption = wrap(paste0(source_note, " The coding of the COICOP and employment status items jumped for many countries in 2021, which looks like a change in how the SPI codes them."), 140)) +
  theme_note() + theme(panel.grid.major.y = element_blank(), panel.grid.major.x = element_line(colour = "grey92"))
save_fig(a5, "A5_bars_item_changes", 10, 6)

# ============================================================================
# A6. Unit chart: which countries began eroding, and when
# ============================================================================
income_labels <- c(L = "Low income", LM = "Lower-middle income", UM = "Upper-middle income", H = "High income")
onset_data <- erosion_sample %>%
  filter(erosion_onset_year > 0, year == first_spi_year) %>%
  mutate(income = factor(income_labels[income_level], levels = income_labels),
         country = recode(country_name, "Myanmar (Burma)" = "Myanmar")) %>%
  arrange(erosion_onset_year, income, country) %>%
  group_by(erosion_onset_year) %>% mutate(position = row_number()) %>% ungroup()

a6 <- ggplot(onset_data, aes(factor(erosion_onset_year), position, fill = income)) +
  geom_tile(width = 0.92, height = 0.9, colour = "white") +
  geom_text(aes(label = country), size = 2.7, colour = "white", fontface = "bold") +
  scale_fill_manual(values = c("Low income" = col_red, "Lower-middle income" = "#d08a6e",
                               "Upper-middle income" = col_grey, "High income" = col_teal), name = NULL, drop = FALSE) +
  labs(title = paste0("The ", nrow(onset_data), " onsets of democratic erosion"),
       subtitle = "Each box is one country, placed in the year its V-Dem autocratization episode began; colour is World Bank income group.",
       x = "Onset year", y = NULL,
       caption = "Source: V-Dem Episodes of Regime Transformation; World Bank income classification.") +
  theme_note() + theme(panel.grid = element_blank(), axis.text.y = element_blank())
save_fig(a6, "A6_onsets_by_year", 10, 4.8)

# ---- Data behind the figures ----------------------------------------------
bind_rows(
  slope_data %>% transmute(figure = "A1", group, indicator = as.character(indicator), year, value = score),
  spaghetti_mean %>% transmute(figure = "A2 (average)", group = "Eroding countries", indicator = as.character(outcome),
                               year = event_time, value = change_since_year_before),
  bar_data %>% transmute(figure = "A5", group, indicator = as.character(item), year = NA_real_, value = change)
) %>% write_csv("results/tables/10_appendix_figure_data.csv")
cat("Saved figures to", out_dir, "\n")
