library(tidyverse)
library(lubridate)
library(zoo)

df_ww <- read_csv("datasets/WastewaterResultsEntryPMMoV_normalized.csv") %>%
  rename(
    sars    = sars_gcl,
    pmmov   = pmmov_gcl,
    n_pmmov = pmmov_normalized_sars_gcl,
    n_flow  = copies_per_day_per_person
  ) %>%
  mutate(
    date_collected = as.Date(date_collected),
    week_end_date = ceiling_date(date_collected, "week", week_start = 1) - days(1)
  )

df_sites <- read_csv("datasets/sites.csv") %>%
  rename(
    sample_location = SampleLocation,
    region = Region,
    population = Population
  )

df_hosp <- read_csv("datasets/hospitalizations.csv")

df_hosp_regional <- df_hosp %>%
  mutate(
    date = as.Date(date),
    week_end_date = ceiling_date(date, "week", week_start = 1) - days(1)
  ) %>%
  group_by(region, week_end_date) %>%
  summarise(
    hosp = mean(hospitalizations, na.rm = TRUE),
    .groups = "drop"
  )

df_cases_regional <- read_csv("datasets/cases_regional.csv") %>%
  rename(
    region = Region,
    cases  = case_7d_avg
  )

df_cases_national <- read_csv("datasets/national_cases_counts.csv") %>%
  rename(
    date  = `Report date`,
    cases = Cases
  ) %>%
  mutate(
    date = as.Date(date),
    cases_7d = rollmean(cases, 7, fill = NA, align = "right")
  )

df_ww <- df_ww %>%
  left_join(
    df_sites %>% select(sample_location, region, population),
    by = "sample_location"
  )

ww_site_week <- df_ww %>%
  group_by(sample_location, region, population, week_end_date) %>%
  summarise(
    sars    = mean(sars, na.rm = TRUE),
    pmmov   = mean(pmmov, na.rm = TRUE),
    n_pmmov = mean(n_pmmov, na.rm = TRUE),
    n_flow  = mean(n_flow, na.rm = TRUE),
    n_samples = n(),
    .groups = "drop"
  )

regional_pop_week <- ww_site_week %>%
  group_by(region, week_end_date) %>%
  summarise(
    regional_population = sum(population, na.rm = TRUE),
    .groups = "drop"
  )

national_pop_week <- regional_pop_week %>%
  group_by(week_end_date) %>%
  summarise(
    national_population = sum(regional_population, na.rm = TRUE),
    .groups = "drop"
  )

ww_weighted <- ww_site_week %>%
  left_join(regional_pop_week, by = c("region", "week_end_date")) %>%
  left_join(national_pop_week, by = "week_end_date") %>%
  mutate(
    w_site_to_region   = population / regional_population,
    w_site_to_national = population / national_population
  )

ww_regional <- ww_weighted %>%
  group_by(region, week_end_date) %>%
  summarise(
    sars_regional    = weighted.mean(sars, w = w_site_to_region, na.rm = TRUE),
    pmmov_regional   = weighted.mean(pmmov,  w = w_site_to_region, na.rm = TRUE),
    n_pmmov_regional = weighted.mean(n_pmmov, w = w_site_to_region, na.rm = TRUE),
    n_flow_regional  = weighted.mean(n_flow, w = w_site_to_region, na.rm = TRUE),
    .groups = "drop"
  )

ww_national <- ww_weighted %>%
  group_by(week_end_date) %>%
  summarise(
    sars_national    = weighted.mean(sars, w = w_site_to_national, na.rm = TRUE),
    pmmov_national   = weighted.mean(pmmov,  w = w_site_to_national, na.rm = TRUE),
    n_pmmov_national = weighted.mean(n_pmmov, w = w_site_to_national, na.rm = TRUE),
    n_flow_national  = weighted.mean(n_flow, w = w_site_to_national, na.rm = TRUE),
    .groups = "drop"
  )

df_corr_national <- ww_national %>%
  transmute(
    date = as.Date(week_end_date),
    sars    = sars_national,
    n_flow  = n_flow_national,
    n_pmmov = n_pmmov_national
  ) %>%
  inner_join(
    df_hosp %>%
      mutate(
        date = as.Date(date),
        week_end_date = ceiling_date(date, "week", week_start = 1) - days(1)
      ) %>%
      group_by(week_end_date) %>%
      summarise(
        hosp = mean(hospitalizations, na.rm = TRUE),
        .groups = "drop"
      ) %>%
      rename(date = week_end_date),
    by = "date"
  ) %>%
  arrange(date)

df_corr_national_cases <- ww_national %>%
  transmute(
    date = as.Date(week_end_date),
    sars    = sars_national,
    n_flow  = n_flow_national,
    n_pmmov = n_pmmov_national
  ) %>%
  inner_join(
    df_cases_national %>% select(date, cases_7d),
    by = "date"
  ) %>%
  arrange(date)

df_corr_regional <- ww_regional %>%
  select(
    region,
    week_end_date,
    sars    = sars_regional,
    n_flow  = n_flow_regional,
    n_pmmov = n_pmmov_regional
  ) %>%
  inner_join(
    df_hosp_regional %>% rename(date = week_end_date, hosp = hosp),
    by = c("region", "week_end_date" = "date")
  ) %>%
  arrange(region, week_end_date)

df_corr_regional_cases <- ww_regional %>%
  select(
    region,
    week_end_date,
    sars    = sars_regional,
    n_flow  = n_flow_regional,
    n_pmmov = n_pmmov_regional
  ) %>%
  inner_join(
    df_cases_regional %>% rename(date = week_end_date, cases = cases),
    by = c("region", "week_end_date" = "date")
  ) %>%
  arrange(region, week_end_date)

corr_by_lag <- function(df, signal, max_lag = 6) {
  map_dfr(0:max_lag, function(lag) {
    tibble(
      lag = lag,
      correlation = cor(
        dplyr::lag(df[[signal]], lag),
        df$hosp,
        use = "complete.obs"
      )
    )
  })
}

corr_by_lag_cases <- function(df, signal, max_lag = 6, outcome = "cases_7d") {
  map_dfr(0:max_lag, function(lag) {
    tibble(
      lag = lag,
      correlation = cor(
        dplyr::lag(df[[signal]], lag),
        df[[outcome]],
        use = "complete.obs"
      )
    )
  })
}

lags_all <- bind_rows(
  corr_by_lag(df_corr_national, "sars")    %>% mutate(signal = "sars"),
  corr_by_lag(df_corr_national, "n_flow")  %>% mutate(signal = "n_flow"),
  corr_by_lag(df_corr_national, "n_pmmov") %>% mutate(signal = "n_pmmov")
)

best_lags <- lags_all %>%
  filter(!is.na(correlation)) %>%
  group_by(signal) %>%
  slice_max(correlation, n = 1, with_ties = FALSE) %>%
  ungroup()

lags_all_cases <- bind_rows(
  corr_by_lag_cases(df_corr_national_cases, "sars")    %>% mutate(signal = "sars"),
  corr_by_lag_cases(df_corr_national_cases, "n_flow")  %>% mutate(signal = "n_flow"),
  corr_by_lag_cases(df_corr_national_cases, "n_pmmov") %>% mutate(signal = "n_pmmov")
)

best_lags_cases <- lags_all_cases %>%
  filter(!is.na(correlation)) %>%
  group_by(signal) %>%
  slice_max(correlation, n = 1, with_ties = FALSE) %>%
  ungroup()

# --- Regional lag curves (hosp) ---
# This was missing entirely: corr_by_lag was only ever applied to the
# national df, so nothing produced lags_all_regional / best_lags_regional,
# which regional_lag_hosp requires.
lags_all_regional <- df_corr_regional %>%
  group_by(region) %>%
  group_modify(~ {
    bind_rows(
      corr_by_lag(.x, "sars")    %>% mutate(signal = "sars"),
      corr_by_lag(.x, "n_flow")  %>% mutate(signal = "n_flow"),
      corr_by_lag(.x, "n_pmmov") %>% mutate(signal = "n_pmmov")
    )
  }) %>%
  ungroup()

best_lags_regional <- lags_all_regional %>%
  filter(!is.na(correlation)) %>%
  group_by(region, signal) %>%
  slice_max(correlation, n = 1, with_ties = FALSE) %>%
  ungroup()

# --- Regional lag curves (cases) ---
lags_all_regional_cases <- df_corr_regional_cases %>%
  group_by(region) %>%
  group_modify(~ {
    bind_rows(
      corr_by_lag_cases(.x, "sars",    outcome = "cases") %>% mutate(signal = "sars"),
      corr_by_lag_cases(.x, "n_flow",  outcome = "cases") %>% mutate(signal = "n_flow"),
      corr_by_lag_cases(.x, "n_pmmov", outcome = "cases") %>% mutate(signal = "n_pmmov")
    )
  }) %>%
  ungroup()

best_lags_regional_cases <- lags_all_regional_cases %>%
  filter(!is.na(correlation)) %>%
  group_by(region, signal) %>%
  slice_max(correlation, n = 1, with_ties = FALSE) %>%
  ungroup()

region_levels <- c(
  "Northland", "Taranaki", "Manawatu-Whanganui", 
  "Otago", "Bay of Plenty", "Waikato", 
  "Canterbury", "Wellington", "Auckland"
)

regional_corr_hosp <- df_corr_regional %>%
  group_by(region) %>%
  summarise(
    sars = cor(sars, hosp, use = "complete.obs"),
    n_flow = cor(n_flow, hosp, use = "complete.obs"),
    n_pmmov = cor(n_pmmov, hosp, use = "complete.obs"),
    .groups = "drop"
  ) %>%
  pivot_longer(
    cols = c(sars, n_flow, n_pmmov),
    names_to = "signal",
    values_to = "correlation"
  ) %>%
  mutate(
    signal = recode(
      signal,
      sars    = "Raw SARS (GC/L)",
      n_flow  = "Flow-normalised",
      n_pmmov = "PMMoV-normalised"
    ),
    region = factor(region, levels = region_levels)
  )

regional_corr_cases <- df_corr_regional_cases %>%
  group_by(region) %>%
  summarise(
    sars = cor(sars, cases, use = "complete.obs"),
    n_flow = cor(n_flow, cases, use = "complete.obs"),
    n_pmmov = cor(n_pmmov, cases, use = "complete.obs"),
    .groups = "drop"
  ) %>%
  pivot_longer(
    cols = c(sars, n_flow, n_pmmov),
    names_to = "signal",
    values_to = "correlation"
  ) %>%
  mutate(
    signal = recode(
      signal,
      sars    = "Raw SARS (GC/L)",
      n_flow  = "Flow-normalised",
      n_pmmov = "PMMoV-normalised"
    ),
    region = factor(region, levels = region_levels)
  )

write_csv(lags_all, "datasets/lags/lags_all_hosp.csv")
write_csv(best_lags, "datasets/lags/best_lags_hosp.csv")
write_csv(lags_all_cases, "datasets/lags/lags_all_cases.csv")
write_csv(best_lags_cases, "datasets/lags/best_lags_cases.csv")

write_csv(lags_all_regional, "datasets/lags/lags_all_regional_hosp.csv")
write_csv(best_lags_regional, "datasets/lags/best_lags_regional_hosp.csv")
write_csv(lags_all_regional_cases, "datasets/lags/lags_all_regional_cases.csv")
write_csv(best_lags_regional_cases, "datasets/lags/best_lags_regional_cases.csv")

write_csv(regional_corr_hosp, "datasets/correlations/regional_corr_hosp.csv")
write_csv(regional_corr_cases, "datasets/correlations/regional_corr_cases.csv")