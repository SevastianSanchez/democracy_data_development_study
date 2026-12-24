# 15 Forest plots of the local projections: EIU (research note) and V-Dem polyarchy (Appendix J, Figure J1)
# No new models: redraws results/tables/01_lp_eiu_estimates.csv and 03_lp_vdem_estimates.csv (falls coded as the size of the fall).
# Goal: show the estimates as separate coefficients, not as one line over time (not an event study).
#   A. Forest plot: one row per dimension and year, estimates drawn sideways, falls and rises side by side.
# Run from the repository root:  Rscript analysis/15_figure2_alternatives.R
# Outputs: results/figures/paper/figure2_alt_forest.png (EIU), figureJ1_forest_vdem.png (V-Dem)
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

read_estimates <- function(file) {
  read_csv(file, show_col_types = FALSE) %>%
    mutate(dimension = factor(dimension_labels[dimension], levels = dimension_labels),
           direction = factor(ifelse(term == "fall", "Per one-point fall in democracy",
                                                     "Per one-point rise in democracy"),
                              levels = c("Per one-point fall in democracy", "Per one-point rise in democracy")),
           year      = factor(year_labels[as.character(horizon)], levels = year_labels),
           significant = p_value < 0.05)
}

paper_theme <- theme_minimal(base_size = 12) +
  theme(panel.grid.minor = element_blank(),
        strip.text = element_text(size = 12, face = "bold"),
        plot.margin = margin(8, 12, 8, 8))

# Forest plot: rows = dimension (bold group label) then its four years; the year is a label, not an axis.
# Filled dot = p < 0.05, hollow = not significant.
forest_plot <- function(estimates) {
  forest <- estimates %>%
    mutate(row = factor(paste(dimension, year, sep = " | "),
                        levels = rev(as.vector(outer(levels(year), levels(dimension),
                                                     function(y, d) paste(d, y, sep = " | "))))))
  ggplot(forest, aes(x = estimate, y = row, colour = dimension)) +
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
}

# EIU (same estimates as Figure 2; used in the research note)
ggsave(file.path(out_dir, "figure2_alt_forest.png"), forest_plot(read_estimates("results/tables/01_lp_eiu_estimates.csv")),
       width = 10, height = 6.2, dpi = 300, bg = "white")
# V-Dem polyarchy x 10 (estimations 4-6; Appendix J, Figure J1)
ggsave(file.path(out_dir, "figureJ1_forest_vdem.png"), forest_plot(read_estimates("results/tables/03_lp_vdem_estimates.csv")),
       width = 10, height = 6.2, dpi = 300, bg = "white")
message("Saved figure2_alt_forest.png (EIU) and figureJ1_forest_vdem.png (V-Dem) to ", out_dir)
