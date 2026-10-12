library(tidyverse)
library(lubridate)

# Script name:
#   Site-level Quality Control for Wastewater SARS-CoV-2 cleaned Data
#
# Description:
#   This script performs comprehensive site-level quality control (QC) on the
#   WastewaterResultsEntryPMMoV_cleaned.csv dataset. QC is applied to ensure
#   sufficient temporal coverage, sampling regularity, and monthly consistency
#   prior to downstream regional aggregation and modelling.
#
# Workflow:
#   1. Load data and preserve original SARS-CoV-2 GC/L values.
#   2. Temporarily exclude invalid SARS-CoV-2 values (NA, 0, 500) for QC metric
#      calculation only.
#   3. Compute per-site QC metrics:
#        - Total months covered
#        - Total number of observations
#        - Monthly sampling statistics (including zero-sample months)
#        - Proportion of months meeting a minimum sampling threshold
#        - Sampling gap statistics (in days between consecutive samples)
#   4. Apply site-level QC exclusion rules:
#        - months_covered < 12
#        - proportion of months with ≥ 3 samples < 70%
#        - total observations < 40
#        - median samples per month < 3
#        - median sampling gap > 14 days
#   5. Merge site-level QC decisions with regional metadata.
#   6. Apply region-level filtering, excluding regions with fewer than
#      3 recommended sites.
#   7. Restore original SARS-CoV-2 GC/L values (including 0 and 500) for all
#      retained sites.
#   8. Output:
#        - A QC-filtered dataset: WastewaterResultsEntryPMMoV_qcd.csv
#        - Lists of excluded and recommended sites with exclusion reasons.
#
# Notes:
#   - Sampling gaps are measured in days using differences between collection
#     dates.
#   - Weekly sampling is assumed; a 14-day median gap threshold allows for
#     occasional missed samples while excluding highly irregular sites.
#   - Monthly consistency is enforced explicitly to penalise long gaps and
#     uneven sampling even when total observation counts are high.


input_csv  <- "datasets/WastewaterResultsEntryPMMoV_cleaned.csv"

MIN_MONTHS_COVERED     <- 12
MIN_OBS                <- 40
MIN_MEDIAN_PER_MONTH   <- 3
MAX_MEDIAN_GAP_DAYS    <- 14

MIN_PROP_MONTHS_GOOD <- 0.70
MIN_OBS_PER_MONTH    <- 3
MIN_SITES_PER_REGION <- 3



df <- read_csv(input_csv, show_col_types = FALSE) %>%
  mutate(date_collected = as.Date(date_collected),
         sars_gcl_original = sars_gcl)

df_qc_calc <- df %>% filter(!is.na(sars_gcl), !sars_gcl %in% c(0, 500))

# Months covered
months_covered <- df_qc_calc %>%
  group_by(sample_location) %>%
  summarise(
    first_month = floor_date(min(date_collected), "month"),
    last_month  = floor_date(max(date_collected), "month"),
    months_covered = interval(first_month, last_month) %/% months(1) + 1,
    .groups = "drop"
  )

# Number of observations
obs_counts <- df_qc_calc %>%
  count(sample_location, name = "n_obs")

# Observations per month

# Site-specific month ranges
site_month_range <- df_qc_calc %>%
  group_by(sample_location) %>%
  summarise(
    start = floor_date(min(date_collected), "month"),
    end   = floor_date(max(date_collected), "month"),
    .groups = "drop"
  )

# Expand to full monthly sequences
full_month_grid <- site_month_range %>%
  rowwise() %>%
  mutate(month = list(seq.Date(start, end, by = "month"))) %>%
  unnest(month) %>%
  ungroup()

# Count actual samples per site-month
samples_per_month <- df_qc_calc %>%
  mutate(month = floor_date(date_collected, "month")) %>%
  count(sample_location, month, name = "n")

# Fill missing months with zero
complete_month_counts <- full_month_grid %>%
  left_join(samples_per_month, by = c("sample_location", "month")) %>%
  mutate(n = replace_na(n, 0))

monthly_quality <- complete_month_counts %>%
  group_by(sample_location) %>%
  summarise(
    n_months_total = n(),
    n_months_good  = sum(n >= MIN_OBS_PER_MONTH),
    prop_good_months = n_months_good / n_months_total,
    .groups = "drop"
  )


# Per-site descriptive stats
monthly_stats <- complete_month_counts %>%
  group_by(sample_location) %>%
  summarise(
    min_per_month    = min(n),
    Q1_per_month     = quantile(n, 0.25),
    median_per_month = median(n),
    mean_per_month   = mean(n),
    Q3_per_month     = quantile(n, 0.75),
    max_per_month    = max(n),
    .groups = "drop"
  )

# Sampling gaps

sampling_gaps <- df_qc_calc %>%
  group_by(sample_location) %>%
  arrange(date_collected) %>%
  mutate(days_between = as.numeric(date_collected - lag(date_collected))) %>%
  ungroup()

sampling_gaps_summary <- sampling_gaps %>%
  group_by(sample_location) %>%
  summarise(
    min_gap    = min(days_between, na.rm = TRUE),
    mean_gap   = mean(days_between, na.rm = TRUE),
    median_gap = median(days_between, na.rm = TRUE),
    sd_gap     = sd(days_between, na.rm = TRUE),
    max_gap    = max(days_between, na.rm = TRUE),
    n_gaps     = sum(!is.na(days_between)),
    .groups = "drop"
  ) %>%
  complete(sample_location = unique(df$sample_location))   # ensure all sites appear

# Replace missing gaps for single-observation sites (Although single observations sites were removed in cleaning_WastewaterResultsEntryPMMoV.R)
sampling_gaps_summary <- sampling_gaps_summary %>%
  mutate(across(c(min_gap, mean_gap, median_gap, sd_gap, max_gap), ~ifelse(is.nan(.), NA, .)),
         n_gaps = replace_na(n_gaps, 0))

# Merge metrics
site_eval <- months_covered %>%
  left_join(obs_counts, by = "sample_location") %>%
  left_join(monthly_stats, by = "sample_location") %>%
  left_join(monthly_quality, by = "sample_location") %>%
  left_join(sampling_gaps_summary, by = "sample_location")


# Apply QC rules
site_decision <- site_eval %>%
  mutate(
    decision = case_when(
      months_covered < MIN_MONTHS_COVERED ~ "Exclude: too few months",
      prop_good_months < MIN_PROP_MONTHS_GOOD ~
        "Exclude: insufficient monthly sampling consistency",
      n_obs < MIN_OBS ~ "Exclude: too few observations",
      median_per_month < MIN_MEDIAN_PER_MONTH ~
        "Exclude: too many months with no samples",
      median_gap > MAX_MEDIAN_GAP_DAYS ~
        "Exclude: sampling too irregular",
      TRUE ~ "Recommended"
    )
  )

# Join region metadata to decisions
df_sites <- read_csv("datasets/sites.csv") %>%
  rename(sample_location = SampleLocation,
         region = Region,
         population = Population)

site_decision_regional <- site_decision %>%
  left_join(
    df_sites %>% select(sample_location, region),
    by = "sample_location"
  )

region_counts <- site_decision_regional %>%
  filter(decision == "Recommended") %>%
  count(region, name = "n_sites")

regions_to_drop <- region_counts %>%
  filter(n_sites < MIN_SITES_PER_REGION) %>%
  pull(region)

site_decision_final <- site_decision_regional %>%
  mutate(
    decision = if_else(
      decision == "Recommended" & region %in% regions_to_drop,
      "Exclude: insufficient sites in region",
      decision
    )
  )





# Recommended sites
recommended_sites <- site_decision_final %>%
  filter(decision == "Recommended") %>%
  pull(sample_location)

df_qcd <- df %>%
  filter(sample_location %in% recommended_sites) %>%
  select(-sars_gcl) %>%
  rename(sars_gcl = sars_gcl_original)

# Excluded sites
excluded_sites <- site_decision_final %>%
  filter(decision != "Recommended") %>%
  select(sample_location, region, decision)


excluded_sites
recommended_sites


write_csv(df_qcd, "datasets/WastewaterResultsEntryPMMoV_qcd.csv")

