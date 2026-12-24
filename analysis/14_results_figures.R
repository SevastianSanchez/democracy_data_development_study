# 14 Figures for the paper's Results section (Figures 2-4)
# No new models: redraws estimates already saved by files 01, 02 and 08 with plain-English labels
# and no in-figure titles (titles and notes sit in the paper, APA style).
# Run from the repository root:  Rscript analysis/14_results_figures.R
# Inputs : results/tables/01_lp_eiu_estimates.csv, 02_cs_erosion_estimates.csv, 08_cs_group_estimates.csv
# Outputs: results/figures/paper/figure2_lp_eiu.png, figure3_erosion_pillars.png, figure4_growth_vs_price.png
#
# Style: Sevastian's Data Viz palette c("#7D7C84", "#af5265", "#f9b97f", "#d3d3d3", "#567b81"),
# theme_minimal, no minor grid lines.

suppressPackageStartupMessages({ library(dplyr); library(readr); library(ggplot2) })

out_dir <- "results/figures/paper"
dir.create(out_dir, showWarnings = FALSE, recursive = TRUE)

dimension_labels <- c(dissemination  = "Dissemination (SPI Pillar 2)",
                      production     = "Production (SPI Pillar 4)",
                      infrastructure = "Infrastructure (SPI Pillar 5)")
dimension_colours <- c("Dissemination (SPI Pillar 2)"  = "#af5265",
                       "Production (SPI Pillar 4)"     = "#7D7C84",
                       "Infrastructure (SPI Pillar 5)" = "#567b81")

paper_theme <- theme_minimal(base_size = 12) +
  theme(panel.grid.minor = element_blank(),
        panel.grid.major.x = element_blank(),
        legend.position = "top", legend.title = element_blank(),
        strip.text = element_text(size = 12, face = "bold"),
        plot.margin = margin(8, 12, 8, 8))

dodge <- position_dodge(width = 0.5)

# ---- Figure 2: local projections on three-year EIU changes -------------------------------------
lp_estimates <- read_csv("results/tables/01_lp_eiu_estimates.csv", show_col_types = FALSE) %>%
  mutate(dimension = factor(dimension_labels[dimension], levels = dimension_labels),
         direction = factor(ifelse(term == "fall", "Per one-point fall in democracy", "Per one-point rise in democracy"),
                            levels = c("Per one-point fall in democracy", "Per one-point rise in democracy")),
         significant = p_value < 0.05)

# Falls are coded as the size of the fall. Falls sit ABOVE rises, each panel with its own x-axis and a gap,
# so the two 0-3 year runs do not read as one continuous line. Filled dot = p < 0.05, hollow = not significant.
figure2_labels <- c("Dissemination (SPI Pillar 2)"  = "Dissemination\n(Pillar 2)",
                    "Production (SPI Pillar 4)"     = "Production\n(Pillar 4)",
                    "Infrastructure (SPI Pillar 5)" = "Infrastructure\n(Pillar 5)")
figure2 <- ggplot(lp_estimates %>%
                    mutate(direction = factor(direction, labels = c("Per one-point\nFALL in\ndemocracy",
                                                                    "Per one-point\nRISE in\ndemocracy"))),
                  aes(x = horizon, y = estimate, colour = dimension)) +
  geom_hline(yintercept = 0, colour = "grey40") +
  geom_linerange(aes(ymin = ci_low, ymax = ci_high), position = dodge, linewidth = 0.8) +
  geom_point(aes(shape = significant), position = dodge, size = 2.4, fill = "white", stroke = 1) +
  scale_shape_manual(values = c(`TRUE` = 16, `FALSE` = 21), guide = "none") +
  # Panel labels sit on the left, legend on the right: the plot is wider than tall without shrinking the panels.
  facet_wrap(~ direction, ncol = 1, scales = "free_x", strip.position = "left") +
  scale_colour_manual(values = dimension_colours, labels = figure2_labels) +
  scale_x_continuous(breaks = 0:3) +
  # One shared y-range set tightly to the lowest and highest interval ends, with small padding; grid every 2.5 points.
  scale_y_continuous(limits = range(c(lp_estimates$ci_low, lp_estimates$ci_high)),
                     breaks = seq(-10, 10, by = 2.5), expand = expansion(mult = 0.03)) +
  labs(x = "Years after the three-year change in the EIU Democracy Index (0 = same year)",
       y = "Change in pillar score (points)") +
  paper_theme +
  theme(legend.position = "right", legend.key.height = unit(30, "pt"), legend.text = element_text(size = 11),
        panel.border = element_rect(colour = "grey80", fill = NA),
        strip.placement = "outside",
        strip.text.y.left = element_text(size = 12, face = "bold", angle = 0, hjust = 1),
        panel.spacing.y = unit(14, "pt"),
        plot.margin = margin(4, 4, 4, 4))
ggsave(file.path(out_dir, "figure2_lp_eiu.png"), figure2, width = 10.5, height = 7, dpi = 300, bg = "white")

# ---- Figure 3: SPI pillars around the onset of democratic erosion -------------------------------
cs_estimates <- read_csv("results/tables/02_cs_erosion_estimates.csv", show_col_types = FALSE) %>%
  mutate(dimension = factor(dimension_labels[dimension], levels = dimension_labels),
         ci_low  = ifelse(event_time == -1, 0, ci_low),
         ci_high = ifelse(event_time == -1, 0, ci_high))

figure3 <- ggplot(cs_estimates, aes(x = event_time, y = estimate, colour = dimension)) +
  geom_hline(yintercept = 0, colour = "grey40") +
  geom_vline(xintercept = -0.5, linetype = "dashed", colour = "grey55") +
  geom_linerange(aes(ymin = ci_low, ymax = ci_high), position = dodge, linewidth = 0.8) +
  geom_point(position = dodge, size = 2.6) +
  scale_colour_manual(values = dimension_colours) +
  scale_x_continuous(breaks = -3:3) +
  labs(x = "Years relative to the onset of democratic erosion (0 = onset year)",
       y = "Change in SPI pillar score\nrelative to the year before onset") +
  paper_theme
ggsave(file.path(out_dir, "figure3_erosion_pillars.png"), figure3, width = 9, height = 4.8, dpi = 300, bg = "white")

# ---- Figure 4: growth and price statistics around the onset of democratic erosion ---------------
group_labels <- c(growth_group          = "Growth statistics (System of National Accounts version and national accounts base year)",
                  price_group_no_coicop = "Price statistics (consumer price index base year)")
group_colours <- setNames(c("#567b81", "#af5265"), group_labels)

group_estimates <- read_csv("results/tables/08_cs_group_estimates.csv", show_col_types = FALSE) %>%
  filter(outcome %in% names(group_labels)) %>%
  mutate(group   = factor(group_labels[outcome], levels = group_labels),
         ci_low  = ifelse(is.na(std_error), 0, estimate - 1.96 * std_error),
         ci_high = ifelse(is.na(std_error), 0, estimate + 1.96 * std_error))

figure4 <- ggplot(group_estimates, aes(x = event_time, y = estimate, colour = group)) +
  geom_hline(yintercept = 0, colour = "grey40") +
  geom_vline(xintercept = -0.5, linetype = "dashed", colour = "grey55") +
  geom_linerange(aes(ymin = ci_low, ymax = ci_high), position = position_dodge(width = 0.4), linewidth = 0.8) +
  geom_point(position = position_dodge(width = 0.4), size = 2.6) +
  scale_colour_manual(values = group_colours) +
  scale_x_continuous(breaks = -3:3) +
  guides(colour = guide_legend(ncol = 1)) +
  labs(x = "Years relative to the onset of democratic erosion (0 = onset year)",
       y = "Change in item score (0-100)\nrelative to the year before onset") +
  paper_theme
ggsave(file.path(out_dir, "figure4_growth_vs_price.png"), figure4, width = 9, height = 5, dpi = 300, bg = "white")

message("Saved Figures 2-4 to ", out_dir)
