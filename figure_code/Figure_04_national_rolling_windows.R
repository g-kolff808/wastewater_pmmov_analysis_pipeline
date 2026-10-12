suppressPackageStartupMessages({
  library(dplyr)
  library(tidyr)
  library(purrr)
  library(readr)
  library(lubridate)
  library(ggplot2)
})

DATA <- "datasets"  

WINDOW_SIZES <- c(4, 6, 8, 10, 12)

SIGNALS <- c("sars", "n_flow", "n_pmmov")
LABELS <- c(sars = "Raw SARS (GC/L)", n_flow = "Flow-normalised", n_pmmov = "PMMoV-normalised")
COLOURS <- c(
  "Raw SARS (GC/L)"   = "salmon",
  "Flow-normalised"   = "steelblue",
  "PMMoV-normalised"  = "seagreen3"
)

safe_cor <- function(x, y) {
  ok <- complete.cases(x, y)
  if (sum(ok) < 3 || sd(x[ok]) == 0 || sd(y[ok]) == 0) return(NA_real_)
  cor(x[ok], y[ok])
}

ww <- read_csv(file.path(DATA, "WastewaterResultsEntryPMMoV_normalized.csv"), show_col_types = FALSE) %>%
  mutate(date_collected = as.Date(date_collected))

sites <- read_csv(file.path(DATA, "sites.csv"), show_col_types = FALSE) %>%
  transmute(sample_location = SampleLocation, region = Region, population = Population)

ww <- ww %>%
  inner_join(sites, by = "sample_location") %>%
  mutate(week_end_date = ceiling_date(date_collected, "week", week_start = 1) - days(1))

site_week <- ww %>%
  group_by(sample_location, region, population, week_end_date) %>%
  summarise(
    sars    = mean(sars_gcl, na.rm = TRUE),
    n_flow  = mean(copies_per_day_per_person, na.rm = TRUE),
    n_pmmov = mean(pmmov_normalized_sars_gcl, na.rm = TRUE),
    .groups = "drop"
  )

pop_weighted <- function(df, group_vars) {
  df %>%
    group_by(across(all_of(group_vars))) %>%
    summarise(
      sars    = weighted.mean(sars, population, na.rm = TRUE),
      n_flow  = weighted.mean(n_flow, population, na.rm = TRUE),
      n_pmmov = weighted.mean(n_pmmov, population, na.rm = TRUE),
      .groups = "drop"
    )
}

ww_national <- pop_weighted(site_week, "week_end_date") %>% arrange(week_end_date)

hosp <- read_csv(file.path(DATA, "hospitalizations.csv"), show_col_types = FALSE) %>%
  mutate(
    date = as.Date(date),
    week_end_date = ceiling_date(date, "week", week_start = 1) - days(1)
  )

hosp_national_weekly <- hosp %>%
  group_by(date) %>%
  summarise(hospitalizations = sum(hospitalizations, na.rm = TRUE), .groups = "drop") %>%
  mutate(week_end_date = ceiling_date(date, "week", week_start = 1) - days(1)) %>%
  group_by(week_end_date) %>%
  summarise(hospitalizations = mean(hospitalizations, na.rm = TRUE), .groups = "drop")

cases_nat <- read_csv(file.path(DATA, "national_cases_counts.csv"), show_col_types = FALSE) %>%
  rename(date = `Report date`, cases = Cases) %>%
  mutate(date = as.Date(date)) %>%
  arrange(date) %>%
  mutate(
    cases_7d = zoo::rollmean(cases, 7, fill = NA, align = "right"),
    week_end_date = ceiling_date(date, "week", week_start = 1) - days(1)
  )

cases_national_weekly <- cases_nat %>%
  group_by(week_end_date) %>%
  summarise(cases_7d = mean(cases_7d, na.rm = TRUE), .groups = "drop")

rolling_corr_series <- function(df, outcome_col, window) {
  outcome <- df[[outcome_col]]
  n <- nrow(df)
  
  out <- map(SIGNALS, function(s) {
    signal_vec <- df[[s]]
    map_dbl(seq_len(n), function(i) {
      lo <- i - window + 1
      if (lo < 1) return(NA_real_)
      safe_cor(signal_vec[lo:i], outcome[lo:i])
    })
  })
  names(out) <- paste0("cor_", SIGNALS)
  
  bind_cols(tibble(date = df$week_end_date), as_tibble(out))
}

sweep <- function(df, outcome_col, outcome_label) {
  map_dfr(WINDOW_SIZES, function(w) {
    rolling_corr_series(df, outcome_col, w) %>% mutate(window = w)
  }) %>%
    pivot_longer(starts_with("cor_"), names_to = "signal", values_to = "correlation") %>%
    mutate(
      signal = recode(signal, !!!setNames(LABELS, paste0("cor_", names(LABELS)))),
      outcome = outcome_label
    )
}

df_nat_hosp <- ww_national %>% inner_join(hosp_national_weekly, by = "week_end_date") %>% arrange(week_end_date)
df_nat_cases <- ww_national %>% inner_join(cases_national_weekly, by = "week_end_date") %>% arrange(week_end_date)

national_long <- bind_rows(
  sweep(df_nat_hosp, "hospitalizations", "Hospitalisations"),
  sweep(df_nat_cases, "cases_7d", "Reported cases")
) %>%
  mutate(signal = factor(signal, levels = names(COLOURS)))

first_valid_dates <- national_long %>%
  filter(window %in% WINDOW_SIZES, !is.na(correlation)) %>%
  group_by(window) %>%
  summarise(first_valid = min(date), .groups = "drop")

plot_start <- max(first_valid_dates$first_valid)

national_full_clean <- national_long %>%
  filter(window %in% WINDOW_SIZES, date >= plot_start)

write_csv(national_full_clean, "datasets/national_full_window_rolling_correlations.csv")

window_nat <- national_full_clean %>%
  ggplot(aes(x = date, y = correlation, colour = signal)) +
  geom_line(linewidth = 0.6) +
  geom_hline(yintercept = 0, colour = "grey60") +
  facet_grid(window ~ outcome, labeller = labeller(window = function(x) paste0(x, "-week window"))) +
  scale_colour_manual(values = COLOURS) +
  scale_y_continuous(limits = c(-1, 1), breaks = seq(-1, 1, 0.5)) +
  labs(x = NULL, y = "Rolling correlation", colour = "Signal") +
  theme_bw(base_size = 14) +
  theme(
    legend.position = "bottom",
    axis.text.x     = element_text(angle = 45, hjust = 1, size = 12),
    axis.text.y     = element_text(size = 12),
    axis.title      = element_text(size = 14),
    strip.text      = element_text(size = 13),
    legend.text     = element_text(size = 12),
    legend.title    = element_text(size = 13)
  )

ggsave("figures/figure_04_national_window_timeseries.png", width = 10, height = 8, dpi = 300)