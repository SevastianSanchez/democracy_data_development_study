# 15 Alternative designs for Figure 2 (local projections on three-year EIU changes)
# No new models: redraws results/tables/01_lp_eiu_estimates.csv (falls coded as the size of the fall).
# Goal: show the estimates as separate coefficients, not as one line over time (not an event study).
#   A. Forest plot: one row per dimension and year, estimates drawn sideways, falls and rises side by side.
#   B. Original layout stacked: falls above rises, each with its own x-axis.
# Run from the repository root:  Rscript analysis/15_figure2_alternatives.R
# Outputs: results/figures/paper/figure2_alt_forest.png, figure2_alt_stacked.png
# Style: Sevastian's Data Viz palette, theme_minimal, no minor grid lines (same as file 14).

suppressPackageStartupMessages({ library(dplyr); library(readr); library(ggplot2) })

out_dir <- "results/figures/paper"
dir.create(out_dir, showWarnings = FALSE, recursive = TRUE)

dimension_labels <- c(dissemination  = "Dissemination (SPI Pillar 2)",
                      production     = "Production (SPI Pillar 4)",
                      infrastructure = "Infrastructure (SPI Pillar 5)")
dimension_colours <- c("Dissemination (SPI Pillar 2)"  = "#af5265",
                       "Production (SPI Pillar 4)"     = "#7D7C84",
                       "Infrastructure (SPI Pillar 5)" = "#567b81")
year_labels <- c("0" = "Year of the change", "1" = "One year after",
                 "2" = "Two years after",    "3" = "Three years after")

estimates <- read_csv("results/tables/01_lp_eiu_estimates.csv", show_col_types = FALSE) %>%
  mutate(dimension = factor(dimension_labels[dimension], levels = dimension_labels),
         direction = factor(ifelse(term == "fall", "Per one-point fall in democracy",
                                                   "Per one-point rise in democracy"),
                            levels = c("Per one-point fall in democracy", "Per one-point rise in democracy")),
         year      = factor(year_labels[as.character(horizon)], levels = year_labels),
         significant = p_value < 0.05)

paper_theme <- theme_minimal(base_size = 12) +
  theme(panel.grid.minor = element_blank(),
        strip.text = element_text(size = 12, face = "bold"),
        plot.margin = margin(8, 12, 8, 8))

# ---- A. Forest plot ------------------------------------------------------------------------------
# Rows: dimension (bold group label) then its four years; the year is a label, not an axis.
forest <- estimates %>%
  mutate(row = factor(paste(dimension, year, sep = " | "),
                      levels = rev(as.vector(outer(levels(year), levels(dimension),
                                                   function(y, d) paste(d, y, sep = " | "))))))
figure_forest <- ggplot(forest, aes(x = estimate, y = row, colour = dimension)) +
  geom_vline(xintercept = 0, colour = "grey40") +
  geom_linerange(aes(xmin = ci_low, xmax = ci_high), linewidth = 0.8) +
  geom_point(aes(shape = significant), size = 2.6, fill = "white", stroke = 1) +
  scale_shape_manual(values = c(`TRUE` = 16, `FALSE` = 21), guide = "none") +
  scale_colour_manual(values = dimension_colours) +
  scale_y_discrete(labels = function(x) sub(".* \\| ", "", x)) +
  facet_grid(dimension ~ direction, scales = "free_y", space = "free_y", switch = "y") +
  labs(x = "Change in SPI pillar score (points)", y = NULL) +
  paper_theme +
  theme(legend.position = "none",
        panel.grid.major.y = element_blank(),
        strip.placement = "outside",
        strip.text.y.left = element_text(angle = 0, hjust = 1, face = "bold"),
        panel.spacing.y = unit(10, "pt"), panel.spacing.x = unit(18, "pt"))
ggsave(file.path(out_dir, "figure2_alt_forest.png"), figure_forest, width = 10, height = 6.2, dpi = 300, bg = "white")

message("Saved figure2_alt_forest.png to ", out_dir)

# ---- B. Original design, stacked -------------------------------------------------------------------
# Same layout as Figure 2 (file 14), but falls sit ABOVE rises, each panel with its own x-axis and a gap,
# so the two 0-3 year runs do not read as one continuous eight-year line. Filled dot = p < 0.05.
figure_stacked <- ggplot(estimates, aes(x = horizon, y = estimate, colour = dimension)) +
  geom_hline(yintercept = 0, colour = "grey40") +
  geom_linerange(aes(ymin = ci_low, ymax = ci_high), position = position_dodge(width = 0.5), linewidth = 0.8) +
  geom_point(aes(shape = significant), position = position_dodge(width = 0.5), size = 2.6, fill = "white", stroke = 1) +
  scale_shape_manual(values = c(`TRUE` = 16, `FALSE` = 21), guide = "none") +
  scale_colour_manual(values = dimension_colours) +
  scale_x_continuous(breaks = 0:3) +
  facet_wrap(~ direction, ncol = 1, scales = "free_x") +
  labs(x = "Years after the change (0 = same year)", y = "Change in SPI pillar score (points)") +
  paper_theme +
  theme(legend.position = "top", legend.title = element_blank(),
        panel.grid.major.x = element_blank(),
        panel.border = element_rect(colour = "grey80", fill = NA),
        strip.text = element_text(size = 12, face = "bold", hjust = 0),
        axis.text.x = element_text(size = 11),
        panel.spacing.y = unit(22, "pt"))
ggsave(file.path(out_dir, "figure2_alt_stacked.png"), figure_stacked, width = 8, height = 8, dpi = 300, bg = "white")
message("Saved figure2_alt_stacked.png to ", out_dir)
