# Plain-label figures for the research note. Reads the results tables from files 08 and 09.
# Run from the repository root: Rscript analysis/note_figures/make_note_figures.R
# Figure 1 intervals = estimate +/- 1.96 x bootstrap standard error.

suppressPackageStartupMessages({library(dplyr); library(readr); library(ggplot2)})

tables_dir  <- "results/tables/"
figures_dir <- "results/figures/"

note_theme <- theme_minimal(base_size = 10) +
  theme(panel.grid.minor = element_blank(), panel.grid.major.x = element_blank(),
        axis.line = element_line(colour = "#555555", linewidth = 0.3),
        legend.position = "top", legend.justification = "left", legend.title = element_blank())

# Figure 1: growth vs price statistics around erosion onset ------------------------------
group_labels <- c(growth_group          = "Growth statistics (national accounts system and GDP base year)",
                  price_group_no_coicop = "Price statistics (CPI base year)")
group_estimates <- read_csv(paste0(tables_dir, "08_cs_group_estimates.csv"), show_col_types = FALSE) %>%
  filter(outcome %in% names(group_labels)) %>%
  mutate(std_error = suppressWarnings(as.numeric(std_error)),
         std_error = ifelse(is.na(std_error), 0, std_error),
         group     = factor(group_labels[outcome], levels = group_labels),
         x_position = event_time + ifelse(outcome == "growth_group", -0.1, 0.1))

event_time_labels <- c("3 years\nbefore", "2 years\nbefore", "1 year\nbefore", "Onset\nyear",
                       "1 year\nafter", "2 years\nafter", "3 years\nafter")
figure_growth_vs_price <- ggplot(group_estimates, aes(x_position, estimate, colour = group)) +
  geom_hline(yintercept = 0, colour = "#555555", linewidth = 0.3) +
  geom_vline(xintercept = -0.5, colour = "#999999", linetype = "dashed", linewidth = 0.3) +
  geom_errorbar(aes(ymin = estimate - 1.96 * std_error, ymax = estimate + 1.96 * std_error), width = 0.12) +
  geom_point(size = 2) +
  scale_colour_manual(values = c("#1f5fbf", "#d9822b")) +
  scale_x_continuous(breaks = -3:3, labels = event_time_labels) +
  labs(x = NULL, y = "Change in score (0 to 100)\nrelative to the year before onset") +
  guides(colour = guide_legend(ncol = 1)) +
  note_theme
ggsave(paste0(figures_dir, "note_fig1_growth_vs_price.png"), figure_growth_vs_price,
       width = 7.5, height = 3.8, dpi = 200, bg = "white")

# Figure 2: leave one eroding country out --------------------------------------------------
country_names <- read_csv("data/output_datasets/analysis_panel.csv", show_col_types = FALSE) %>%
  distinct(country_code, country_name)
leave_one_out <- read_csv(paste0(tables_dir, "09_leave_one_out.csv"), show_col_types = FALSE) %>%
  filter(comparison == "growth_vs_price_no_coicop", event_time %in% 1:2) %>%
  left_join(country_names, by = c("dropped" = "country_code")) %>%
  mutate(is_full_sample = startsWith(dropped, "none"),
         label = ifelse(is_full_sample, "Full sample", coalesce(country_name, dropped)),
         horizon = factor(ifelse(event_time == 1, "One year after onset", "Two years after onset"),
                          levels = c("One year after onset", "Two years after onset")))
label_order <- c(sort(unique(leave_one_out$label[!leave_one_out$is_full_sample]), decreasing = TRUE), "Full sample")
leave_one_out$label <- factor(leave_one_out$label, levels = label_order)

figure_leave_one_out <- ggplot(leave_one_out, aes(estimate, label, colour = is_full_sample)) +
  geom_vline(xintercept = 0, colour = "#555555", linewidth = 0.3) +
  geom_errorbarh(aes(xmin = ci_low, xmax = ci_high), height = 0) +
  geom_point(size = 1.4) +
  scale_colour_manual(values = c(`FALSE` = "#333333", `TRUE` = "#c0392b"), guide = "none") +
  facet_wrap(~ horizon) +
  labs(x = "Gap: growth minus price (points)", y = "Eroding country left out") +
  note_theme + theme(panel.grid.major.y = element_blank(), axis.text.y = element_text(size = 7.5))
ggsave(paste0(figures_dir, "note_fig2_leave_one_out.png"), figure_leave_one_out,
       width = 7.5, height = 6.2, dpi = 200, bg = "white")
