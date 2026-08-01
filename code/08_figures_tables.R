################################################################################
# 08_figures_tables.R
# Generate all figures and summary tables for the manuscript
################################################################################

rm(list = ls())

library(tidyverse)
library(ggplot2)
library(patchwork)

# Load results
primary_results <- read_csv("output/tables/primary_analysis_all_imputations.csv")
tertile_results <- read_csv("output/tables/tertile_analysis_results.csv")
subgroup_results <- read_csv("output/tables/subgroup_analysis_results.csv")
sensitivity_results <- read_csv("output/tables/sensitivity_analysis_results.csv")
threshold_results <- read_csv("output/tables/threshold_analysis_results.csv")

################################################################################
# Figure 1: Forest plot of subgroup analysis
################################################################################

# Create forest plot
subgroup_plot <- ggplot(subgroup_results, aes(x = OR, y = reorder(subgroup, OR))) +
  geom_vline(xintercept = 1, linetype = "dashed", color = "gray50") +
  geom_errorbarh(aes(xmin = CI_lower, xmax = CI_upper), height = 0.3, color = "blue") +
  geom_point(size = 3, color = "blue") +
  labs(
    x = "Odds Ratio (95% CI)",
    y = "",
    title = "Subgroup Analysis: ALP and Genetic PD Status"
  ) +
  scale_x_log10() +
  theme_minimal(base_size = 12)

ggsave("output/figures/figure2_forest_plot.png", plot = subgroup_plot, width = 10, height = 6, dpi = 300)

################################################################################
# Figure 2: Sensitivity analysis forest plot
################################################################################

sensitivity_plot <- ggplot(sensitivity_results, aes(x = OR, y = reorder(analysis, OR))) +
  geom_vline(xintercept = 1, linetype = "dashed", color = "gray50") +
  geom_errorbarh(aes(xmin = CI_lower, xmax = CI_upper), height = 0.3, color = "darkgreen") +
  geom_point(size = 3, color = "darkgreen") +
  labs(
    x = "Odds Ratio (95% CI)",
    y = "",
    title = "Sensitivity Analysis: ALP and Genetic PD Status"
  ) +
  scale_x_log10() +
  theme_minimal(base_size = 12)

ggsave("output/figures/figure3_sensitivity_plot.png", plot = sensitivity_plot, width = 10, height = 5, dpi = 300)
