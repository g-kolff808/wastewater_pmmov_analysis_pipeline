
# Figure 2:

suppressPackageStartupMessages({
  library(tidyverse)
  library(lubridate)
  library(patchwork)
  library(readr)
})

data_dir <- "datasets/"
out_dir  <- "figures/"
dir.create(out_dir, showWarnings = FALSE, recursive = TRUE)

# --- 1. Load Datasets ------------------------------------------------

ww <- read_csv(file.path(data_dir, "WastewaterResultsEntryPMMoV_cleaned.csv"), show_col_types = FALSE)
sites <- read_csv(file.path(data_dir, "sites.csv"), show_col_types = FALSE) %>%
  transmute(sample_location = SampleLocation, population = Population)

cases_nat <- read_csv(file.path(data_dir, "national_cases_counts.csv"), show_col_types = FALSE) %>%
  rename(date = `Report date`, cases = Cases) %>%
  mutate(date = as.Date(date))

hosp_daily <- read_csv(file.path(data_dir, "hospitalizations.csv"), show_col_types = FALSE) %>%
  mutate(date = as.Date(date)) %>%
  group_by(date) %>%
  summarise(hospitalizations = sum(hospitalizations, na.rm = TRUE), .groups = "drop")

# --- 2. Process Wastewater & Aggregate Nationally ----------------------

ww_sites <- ww %>%
  mutate(pmmov_normalized_sars_gcl = (sars_gcl / pmmov_gcl) * 100000) %>%
  filter(sars_gcl > 500) %>%
  inner_join(sites, by = "sample_location") %>%
  mutate(week_end_date = ceiling_date(date_collected, "week", week_start = 1) - days(1))

site_week <- ww_sites %>%
  group_by(sample_location, population, week_end_date) %>%
  summarise(
    sars    = mean(sars_gcl, na.rm = TRUE),
    n_flow  = mean(copies_per_day_per_person, na.rm = TRUE),
    n_pmmov = mean(pmmov_normalized_sars_gcl, na.rm = TRUE),
    .groups = "drop"
  )

national_ww <- site_week %>%
  group_by(week_end_date) %>%
  summarise(
    sars    = weighted.mean(sars, population, na.rm = TRUE),
    n_flow  = weighted.mean(n_flow, population, na.rm = TRUE),
    n_pmmov = weighted.mean(n_pmmov, population, na.rm = TRUE),
    .groups = "drop"
  )

cases_weekly <- cases_nat %>%
  mutate(week_end_date = ceiling_date(date, "week", week_start = 1) - days(1)) %>%
  group_by(week_end_date) %>%
  summarise(cases = mean(cases, na.rm = TRUE), .groups = "drop")

hosp_weekly <- hosp_daily %>%
  mutate(week_end_date = ceiling_date(date, "week", week_start = 1) - days(1)) %>%
  group_by(week_end_date) %>%
  summarise(hospitalizations = mean(hospitalizations, na.rm = TRUE), .groups = "drop")

df_cases <- national_ww %>% inner_join(cases_weekly, by = "week_end_date") %>% drop_na(sars, cases)
df_hosp  <- national_ww %>% inner_join(hosp_weekly, by = "week_end_date") %>% drop_na(sars, hospitalizations)

x_start_cases <- min(df_cases$week_end_date, na.rm = TRUE)
x_end_cases   <- max(df_cases$week_end_date, na.rm = TRUE)

x_start_hosp  <- min(df_hosp$week_end_date, na.rm = TRUE)
x_end_hosp    <- max(df_hosp$week_end_date, na.rm = TRUE)

# --- 3. Build Plots (Dotted Lines, grey30, Alpha 0.1 Legend) --------

base_theme <- theme_bw(base_size = 13) +
  theme(
    panel.grid.minor      = element_blank(),
    plot.title            = element_text(size = 14, face = "plain", hjust = 0),
    legend.position       = c(0.78, 0.88),
    legend.background     = element_rect(fill = alpha("white", 0.1), colour = NA),
    legend.box.background = element_rect(fill = alpha("white", 0.1), colour = NA),
    legend.title          = element_blank(),
    legend.key.size       = unit(0.8, "lines"),
    legend.text           = element_text(size = 10)
  )

p1 <- ggplot(df_cases, aes(week_end_date)) +
  geom_line(aes(y = sars, colour = "Wastewater"), linewidth = 0.7) +
  geom_line(aes(y = cases * (max(df_cases$sars, na.rm=TRUE) / max(df_cases$cases, na.rm=TRUE)), colour = "Reported cases"), linetype = "dotted", linewidth = 0.7) +
  scale_x_date(date_breaks = "1 year", date_labels = "%Y", expand = c(0, 0)) +
  coord_cartesian(xlim = c(x_start_cases, x_end_cases), expand = FALSE) +
  scale_y_continuous(sec.axis = sec_axis(~ . * (max(df_cases$cases, na.rm=TRUE) / max(df_cases$sars, na.rm=TRUE)), name = "Reported cases per day")) +
  scale_colour_manual(values = c("Wastewater" = "#F8766D", "Reported cases" = "grey30")) +
  labs(x = NULL, y = "Genome copies per litre", title = "Raw-Signal vs Reported cases") +
  base_theme

p2 <- ggplot(df_cases, aes(week_end_date)) +
  geom_line(aes(y = n_flow, colour = "Wastewater"), linewidth = 0.7) +
  geom_line(aes(y = cases * (max(df_cases$n_flow, na.rm=TRUE) / max(df_cases$cases, na.rm=TRUE)), colour = "Reported cases"), linetype = "dotted", linewidth = 0.7) +
  scale_x_date(date_breaks = "1 year", date_labels = "%Y", expand = c(0, 0)) +
  coord_cartesian(xlim = c(x_start_cases, x_end_cases), expand = FALSE) +
  scale_y_continuous(sec.axis = sec_axis(~ . * (max(df_cases$cases, na.rm=TRUE) / max(df_cases$n_flow, na.rm=TRUE)), name = "Reported cases per day")) +
  scale_colour_manual(values = c("Wastewater" = "#3B6E9B", "Reported cases" = "grey30")) +
  labs(x = NULL, y = "Genome copies per person per day", title = "Flow-Signal vs Reported cases") +
  base_theme

p3 <- ggplot(df_cases, aes(week_end_date)) +
  geom_line(aes(y = n_pmmov, colour = "Wastewater"), linewidth = 0.7) +
  geom_line(aes(y = cases * (max(df_cases$n_pmmov, na.rm=TRUE) / max(df_cases$cases, na.rm=TRUE)), colour = "Reported cases"), linetype = "dotted", linewidth = 0.7) +
  scale_x_date(date_breaks = "1 year", date_labels = "%Y", expand = c(0, 0)) +
  coord_cartesian(xlim = c(x_start_cases, x_end_cases), expand = FALSE) +
  scale_y_continuous(sec.axis = sec_axis(~ . * (max(df_cases$cases, na.rm=TRUE) / max(df_cases$n_pmmov, na.rm=TRUE)), name = "Reported cases per day")) +
  scale_colour_manual(values = c("Wastewater" = "#3FCF7F", "Reported cases" = "grey30")) +
  labs(x = NULL, y = "Unitless", title = "PMMoV-Signal vs Reported cases") +
  base_theme

p4 <- ggplot(df_hosp, aes(week_end_date)) +
  geom_line(aes(y = sars, colour = "Wastewater"), linewidth = 0.7) +
  geom_line(aes(y = hospitalizations * (max(df_hosp$sars, na.rm=TRUE) / max(df_hosp$hospitalizations, na.rm=TRUE)), colour = "Hospitalisations"), linetype = "dotted", linewidth = 0.7) +
  scale_x_date(date_breaks = "1 year", date_labels = "%Y", expand = c(0, 0)) +
  coord_cartesian(xlim = c(x_start_hosp, x_end_hosp), expand = FALSE) +
  scale_y_continuous(sec.axis = sec_axis(~ . * (max(df_hosp$hospitalizations, na.rm=TRUE) / max(df_hosp$sars, na.rm=TRUE)), name = "Hospitalisations per day")) +
  scale_colour_manual(values = c("Wastewater" = "#F8766D", "Hospitalisations" = "grey30")) +
  labs(x = NULL, y = "Genome copies per litre", title = "Raw-Signal vs Hospitalisations") +
  base_theme

p5 <- ggplot(df_hosp, aes(week_end_date)) +
  geom_line(aes(y = n_flow, colour = "Wastewater"), linewidth = 0.7) +
  geom_line(aes(y = hospitalizations * (max(df_hosp$n_flow, na.rm=TRUE) / max(df_hosp$hospitalizations, na.rm=TRUE)), colour = "Hospitalisations"), linetype = "dotted", linewidth = 0.7) +
  scale_x_date(date_breaks = "1 year", date_labels = "%Y", expand = c(0, 0)) +
  coord_cartesian(xlim = c(x_start_hosp, x_end_hosp), expand = FALSE) +
  scale_y_continuous(sec.axis = sec_axis(~ . * (max(df_hosp$hospitalizations, na.rm=TRUE) / max(df_hosp$n_flow, na.rm=TRUE)), name = "Hospitalisations per day")) +
  scale_colour_manual(values = c("Wastewater" = "#3B6E9B", "Hospitalisations" = "grey30")) +
  labs(x = NULL, y = "Genome copies per person per day", title = "Flow-Signal vs Hospitalisations") +
  base_theme

p6 <- ggplot(df_hosp, aes(week_end_date)) +
  geom_line(aes(y = n_pmmov, colour = "Wastewater"), linewidth = 0.7) +
  geom_line(aes(y = hospitalizations * (max(df_hosp$n_pmmov, na.rm=TRUE) / max(df_hosp$hospitalizations, na.rm=TRUE)), colour = "Hospitalisations"), linetype = "dotted", linewidth = 0.7) +
  scale_x_date(date_breaks = "1 year", date_labels = "%Y", expand = c(0, 0)) +
  coord_cartesian(xlim = c(x_start_hosp, x_end_hosp), expand = FALSE) +
  scale_y_continuous(sec.axis = sec_axis(~ . * (max(df_hosp$hospitalizations, na.rm=TRUE) / max(df_hosp$n_pmmov, na.rm=TRUE)), name = "Hospitalisations per day")) +
  scale_colour_manual(values = c("Wastewater" = "#3FCF7F", "Hospitalisations" = "grey30")) +
  labs(x = NULL, y = "Unitless", title = "PMMoV-Signal vs Hospitalisations") +
  base_theme

fig2_grid <- (p1 | p2 | p3) / (p4 | p5 | p6)

ggsave(file.path(out_dir, "figure_02_national_signals_comparison.png"), fig2_grid, width = 15, height = 9, dpi = 300, bg = "white")