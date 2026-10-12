source("config.R")

lags_all <- lags_all %>%
  mutate(correlation = ifelse(is.na(correlation), 0, correlation))

best_lags <- best_lags %>%
  arrange(lag, desc(correlation)) %>%
  group_by(lag) %>%
  mutate(
    label_y = correlation - 0.06 * row_number()
  ) %>%
  ungroup()

nat_lag_hosp <- ggplot(
  lags_all,
  aes(x = lag, y = correlation, colour = signal, linetype = signal)
) +
  geom_line(linewidth = 1) +
  
  geom_vline(
    data = best_lags,
    aes(xintercept = lag, colour = signal),
    linetype = "dotted",
    linewidth = 0.8,
    show.legend = FALSE
  ) +
  
  geom_text(
    data = best_lags,
    aes(
      x = lag,
      y = label_y,
      label = round(correlation, 2),
      colour = signal
    ),
    hjust = -0.3,
    vjust = 2,
    show.legend = FALSE) +
  scale_y_continuous(
    limits = c(-0.2, 1),
    breaks = seq(-0.2, 1, 0.2)
  ) +
  scale_x_continuous(
    limits = c(0, 6),
    breaks = seq(0, 6, 1)
  ) +
  scale_color_manual(
    values = c(
      "n_flow"  = "steelblue",
      "n_pmmov" = "seagreen3",
      "sars"    = "salmon"
    ),
    labels = c(
      "Flow-normalised",
      "PMMoV-normalised",
      "Raw SARS (GC/L)"
    )
  ) +
  scale_linetype_manual(
    values = c("solid", "solid", "dashed"),
    labels = c(
      "Flow-normalised",
      "PMMoV-normalised",
      "Raw SARS (GC/L)"
    )
  ) +
  labs(
    title = "National lag–correlation curves",
    subtitle = "Population-weighted wastewater signals vs hospitalisations",
    x = "Lag (weeks)",
    y = "Correlation",
    colour = "Signal",
    linetype = "Signal"
  ) +
  theme_bw()


lags_all_cases <- lags_all_cases %>%
  mutate(correlation = ifelse(is.na(correlation), 0, correlation))

best_lags_cases <- best_lags_cases %>%
  arrange(lag, desc(correlation)) %>%
  group_by(lag) %>%
  mutate(
    label_y = correlation - 0.06 * row_number()
  ) %>%
  ungroup()

nat_lag_cases <- ggplot(
  lags_all_cases,
  aes(x = lag, y = correlation, colour = signal, linetype = signal)
) +
  geom_line(linewidth = 1) +
  
  geom_vline(
    data = best_lags_cases,
    aes(xintercept = lag, colour = signal),
    linetype = "dotted",
    linewidth = 0.8,
    show.legend = FALSE
  ) +
  
  geom_text(
    data = best_lags_cases,
    aes(
      x = lag,
      y = label_y,
      label = round(correlation, 2),
      colour = signal
    ),
    hjust = -0.3,
    vjust = 2,
    show.legend = FALSE) +
  scale_y_continuous(
    limits = c(-0.2, 1),
    breaks = seq(-0.2, 1, 0.2)
  ) +
  scale_x_continuous(
    limits = c(0, 6),
    breaks = seq(0, 6, 1)
  ) +
  scale_color_manual(
    values = c(
      "n_flow"  = "steelblue",
      "n_pmmov" = "seagreen3",
      "sars"    = "salmon"
    ),
    labels = c(
      "Flow-normalised",
      "PMMoV-normalised",
      "Raw SARS (GC/L)"
    )
  ) +
  scale_linetype_manual(
    values = c("solid", "solid", "dashed"),
    labels = c(
      "Flow-normalised",
      "PMMoV-normalised",
      "Raw SARS (GC/L)"
    )
  ) +
  labs(
    title = "National lag–correlation curves",
    subtitle = "Population-weighted wastewater signals vs reported cases",
    x = "Lag (weeks)",
    y = "Correlation",
    colour = "Signal",
    linetype = "Signal"
  ) +
  theme_bw()


lags_all_regional <- lags_all_regional %>%
  mutate(
    signal = factor(
      signal,
      levels = c("sars", "n_flow", "n_pmmov")
    )
  )

regional_lag_hosp <- lags_all_regional %>%
  ggplot(aes(x = lag, y = correlation,
             colour = signal, linetype = signal)) +
  geom_line(linewidth = 0.7) +
  
  geom_vline(
    data = best_lags_regional,
    aes(xintercept = lag, colour = signal),
    linetype = "dotted",
    linewidth = 0.8,
    show.legend = FALSE
  ) +
  facet_wrap(~ region, scales = "free_y") +
  scale_x_continuous(
    limits = c(0, 6),
    breaks = seq(0, 6, 1),
    expand = expansion(mult = 0.02)
  ) +
  scale_y_continuous(
    limits = c(-0.2, 1),
    breaks = seq(-0.2, 1, 0.2)
  ) +
  scale_color_manual(
    values = c(
      "sars"    = "salmon",
      "n_flow"  = "steelblue",
      "n_pmmov" = "seagreen3"
    ),
    labels = c(
      "Raw SARS (GC/L)",
      "Flow-normalised",
      "PMMoV-normalised"
    )
  ) +
  scale_linetype_manual(
    values = c("dashed", "solid", "solid"),
    labels = c(
      "Raw SARS (GC/L)",
      "Flow-normalised",
      "PMMoV-normalised"
    )
  ) +
  labs(
    title = "Regional lag–correlation curves",
    subtitle = "Weekly population-weighted wastewater vs hospitalisations",
    x = "Lag (weeks)",
    y = "Correlation",
    colour = "Signal",
    linetype = "Signal"
  ) +
  theme_bw()


lags_all_regional_cases <- lags_all_regional_cases %>%
  mutate(
    signal = factor(
      signal,
      levels = c("sars", "n_flow", "n_pmmov")
    )
  )

regional_lag_cases <- lags_all_regional_cases %>%
  ggplot(aes(x = lag, y = correlation,
             colour = signal, linetype = signal)) +
  geom_line(linewidth = 0.7) +
  geom_vline(
    data = best_lags_regional_cases,
    aes(xintercept = lag, colour = signal),
    linetype = "dotted",
    linewidth = 0.8,
    show.legend = FALSE
  ) +
  facet_wrap(~ region, scales = "free_y") +
  scale_x_continuous(
    limits = c(0, 6),
    breaks = seq(0, 6, 1),
    expand = expansion(mult = 0.02)
  ) +
  scale_y_continuous(
    limits = c(-0.2, 1),
    breaks = seq(-0.2, 1, 0.2)
  ) +
  scale_color_manual(
    values = c(
      "sars" = "salmon",
      "n_flow" = "steelblue",
      "n_pmmov" = "seagreen3"
    ),
    labels = c(
      "Raw SARS (GC/L)",
      "Flow-normalised",
      "PMMoV-normalised"
    )
  ) +
  scale_linetype_manual(
    values = c("dashed", "solid", "solid"),
    labels = c(
      "Raw SARS (GC/L)",
      "Flow-normalised",
      "PMMoV-normalised"
    )
  ) +
  labs(
    title = "Regional lag–correlation curves",
    subtitle = "Weekly population-weighted wastewater vs reported cases",
    x = "Lag (weeks)",
    y = "Correlation",
    colour = "Signal",
    linetype = "Signal"
  ) +
  theme_bw()


library(patchwork)

nat_lag_hosp <- nat_lag_hosp + theme(legend.position = "bottom")
nat_lag_cases <- nat_lag_cases + theme(legend.position = "bottom")

combined_national <- (nat_lag_hosp / nat_lag_cases) +
  plot_layout(guides = "collect")


regional_lag_hosp <- regional_lag_hosp #+ theme(legend.position = "bottom")
regional_lag_cases <- regional_lag_cases #+ theme(legend.position = "bottom")

combined_regional <- (regional_lag_hosp / regional_lag_cases) +
  plot_layout(guides = "collect")

ggsave(file.path(figure_dir, "figure_03_national_lag_curves.png"), combined_national)
