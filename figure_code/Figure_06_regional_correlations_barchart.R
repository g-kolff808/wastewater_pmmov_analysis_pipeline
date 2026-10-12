library(ggplot2)
library(patchwork)
library(tidyverse)


#### corrs between signals. #####


regional_corr_cases <- read_csv("datasets/correlations/regional_corr_cases.csv")

regional_corr_hosp <- read_csv("datasets/correlations/regional_corr_hosp.csv")

p_hosp <- ggplot(regional_corr_hosp, aes(x = correlation, y = region, fill = signal)) +
  geom_col(position = "dodge", width = 0.75) +
  scale_fill_manual(values = c(
    "Raw SARS (GC/L)"   = "salmon",
    "Flow-normalised"  = "steelblue",
    "PMMoV-normalised" = "seagreen3"
  )) +
  labs(
    title = "Regional correlation with hospitalisations",
    x = "Correlation", y = "Region", fill = "Signal"
  ) +
  theme_bw()

p_cases <- ggplot(regional_corr_cases, aes(x = correlation, y = region, fill = signal)) +
  geom_col(position = "dodge", width = 0.75) +
  scale_fill_manual(values = c(
    "Raw SARS (GC/L)"   = "salmon",
    "Flow-normalised"  = "steelblue",
    "PMMoV-normalised" = "seagreen3"
  )) +
  labs(
    title = "Regional correlation with reported cases",
    x = "Correlation", y = "Region", fill = "Signal"
  ) +
  theme_bw()

combined_plot <- (p_hosp + p_cases) +
  plot_layout(guides = "collect") +
  plot_annotation(tag_levels = "A")

ggsave("figures/figure_06_regional_corr_combined.png", combined_plot, width = 14, height = 6, dpi = 300)