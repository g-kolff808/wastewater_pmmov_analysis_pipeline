# figures/figure_01_national_overview.R
#
# Figure 1: National overview.
# Reported cases, hospital admissions, raw SARS-CoV-2, flow-normalised
# SARS-CoV-2, raw PMMoV, PMMoV-normalised SARS-CoV-2, population coverage,
# and number of contributing sites — all at national weekly
# (population-weighted) resolution.

suppressPackageStartupMessages({
  library(tidyverse)
  library(lubridate)
  library(patchwork)
  library(zoo)
})

source("config.R")
source("R/utils.R")

# --- reported cases and hospital admissions --------------------------------

cases <- read_csv(file.path(data_dir, "national_cases_counts.csv"),
                  show_col_types = FALSE) %>%
  rename(date = 1, cases = 2) %>%
  mutate(date = as.Date(date)) %>%
  arrange(date) %>%
  mutate(cases_7d = roll7(cases)) %>%
  filter(date >= study_start, date <= study_end)

hosp <- read_csv(file.path(data_dir, "hospitalizations.csv"),
                 show_col_types = FALSE) %>%
  mutate(date = as.Date(date)) %>%
  group_by(date) %>%
  summarise(hosp = sum(hospitalizations, na.rm = TRUE), .groups = "drop") %>%
  arrange(date) %>%
  mutate(hosp_7d = roll7(hosp)) %>%
  filter(date >= study_start, date <= study_end)

# --- wastewater signals, aggregated to national weekly ---------------------

sites <- read_csv(file.path(data_dir, "sites.csv"), show_col_types = FALSE) %>%
  transmute(sample_location = SampleLocation, population = Population)

ww_sites <- read_csv(
  file.path(data_dir, "WastewaterResultsEntryPMMoV_cleaned.csv"),
  show_col_types = FALSE
) %>%
  filter(sars_gcl > 500) %>%   # drop ND (0) and <LOQ (500) reporting codes
  mutate(
    n_pmmov       = (sars_gcl / pmmov_gcl) * 1e5,
    week_end_date = floor_date(date_collected, "week", week_start = 1) + days(6)
  ) %>%
  inner_join(sites, by = "sample_location")

# average multiple samples per site-week, then population-weight across sites
site_week <- ww_sites %>%
  group_by(sample_location, population, week_end_date) %>%
  summarise(
    sars    = mean(sars_gcl, na.rm = TRUE),
    pmmov   = mean(pmmov_gcl, na.rm = TRUE),
    n_flow  = mean(copies_per_day_per_person, na.rm = TRUE),
    n_pmmov = mean(n_pmmov, na.rm = TRUE),
    .groups = "drop"
  )

national_ww <- site_week %>%
  group_by(week_end_date) %>%
  summarise(
    sars     = weighted.mean(sars, population, na.rm = TRUE),
    pmmov    = weighted.mean(pmmov, population, na.rm = TRUE),
    n_flow   = weighted.mean(n_flow, population, na.rm = TRUE),
    n_pmmov  = weighted.mean(n_pmmov, population, na.rm = TRUE),
    coverage = sum(population, na.rm = TRUE) / nz_pop,
    n_sites  = n(),
    .groups = "drop"
  ) %>%
  filter(week_end_date >= study_start, week_end_date <= study_end)

# --- panels ------------------------------------------------------------

no_x <- theme(axis.text.x = element_blank())

p_cases <- ggplot(cases, aes(date)) +
  geom_col(aes(y = cases), fill = col_cases, width = 1) +
  geom_line(aes(y = cases_7d), linewidth = 0.4) +
  x_scale + base_theme + no_x +
  labs(y = "Reported cases", title = "(a)")

p_hosp <- ggplot(hosp, aes(date)) +
  geom_col(aes(y = hosp), fill = col_hosp, width = 1) +
  geom_line(aes(y = hosp_7d), linewidth = 0.4) +
  x_scale + base_theme + no_x +
  labs(y = "Hospital admissions", title = "(b)")

p_raw <- ggplot(national_ww, aes(week_end_date, sars)) +
  geom_line(colour = col_raw, linewidth = 0.5) +
  x_scale + base_theme + no_x +
  labs(y = "SARS-CoV-2 (GC/L)", title = "(c)")

p_flow <- ggplot(national_ww, aes(week_end_date, n_flow)) +
  geom_line(colour = col_flow, linewidth = 0.5) +
  x_scale + base_theme + no_x +
  labs(y = "SARS-CoV-2 (GC/person/day)", title = "(d)")

p_pmmov <- ggplot(national_ww, aes(week_end_date, pmmov)) +
  geom_line(colour = col_pmmov, linewidth = 0.5) +
  x_scale + base_theme + no_x +
  labs(y = "PMMoV (GC/L)", title = "(e)")

p_norm <- ggplot(national_ww, aes(week_end_date, n_pmmov)) +
  geom_line(colour = col_norm, linewidth = 0.5) +
  x_scale + base_theme + no_x +
  labs(y = expression("SARS-CoV-2 / PMMoV" ~ (x10^5)), title = "(f)")

p_cov <- ggplot(national_ww, aes(week_end_date, coverage)) +
  geom_col(fill = "grey40", width = 3) +
  scale_y_continuous(limits = c(0, 1)) +
  x_scale + base_theme +
  labs(x = "Date", y = "Prop. covered", title = "(g)")

p_sites <- ggplot(national_ww, aes(week_end_date, n_sites)) +
  geom_col(fill = "grey40", width = 3) +
  x_scale + base_theme +
  labs(x = "Date", y = "Number of sites", title = "(h)")

fig1 <- (p_cases | p_hosp) /
  (p_raw   | p_flow) /
  (p_pmmov | p_norm) /
  (p_cov   | p_sites)

ggsave(file.path(figure_dir, "figure_01_national_overview.png"),
       fig1, width = 10, height = 12, dpi = 300, bg = "white")