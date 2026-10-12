library(tidyverse)
library(lubridate)

# This script loads the standardized PMMoV wastewater dataset and performs
# full pre-normalisation data cleaning and augmentation.
#
# The cleaning steps include:
#   1. Correcting known date errors by swapping day and month for specific rows.
#   2. Removing rows with missing SARS-CoV-2 GC/L, PMMoV GC/L, or collection date.
#   3. Removing duplicate sampling dates per site, keeping the first occurrence.
#   4. Excluding the AU_Mangere catchment aggregate and sites with fewer than
#      10 total observations.
#   5. Joining an external dataset (ww_data_all.csv) to add
#      copies_per_day_per_person based on exact site and date matching.
#   6. Removing rows without a valid copies_per_day_perå_person value,
#      ensuring only complete observations are retained.
#
# The script outputs:
#   - The list of corrected rows
#   - The list of duplicate rows removed
#   - The list of sites removed
#   - A fully cleaned and augmented dataset saved as
#     WastewaterResultsEntryPMMoV_cleaned.csv
#
# The resulting dataset is suitable for downstream normalization and
# quality control analyses.


df <- read_csv("datasets/WastewaterResultsEntryPMMoV_standardized.csv")

swap_day_month <- function(date) {
  d <- day(date)
  m <- month(date)
  y <- year(date)
  make_date(y, d, m)
}

# Specific rows here:
rows_to_swap <- c(
  13758:13781, 
  3313:3314, 
  5300
)

corrected <- df[rows_to_swap, c("sample_no", "date_collected")]

df <- df %>%
  mutate(date_collected = if_else(
    row_number() %in% rows_to_swap,
    swap_day_month(date_collected),
    date_collected)
  ) %>%
  filter(
    !is.na(sars_gcl),
    !is.na(pmmov_gcl),
    !is.na(date_collected)
  )


single_sample_sites <- df %>%
  count(sample_location) %>%
  filter(n < 10) %>%
  pull(sample_location)

sites_removed <- c("AU_Mangere", single_sample_sites)

df <- df %>%
  filter(!sample_location %in% sites_removed)

# Handling duplicated dates per location:
duplicates_removed <- df %>%
  group_by(sample_location, date_collected) %>%
  filter(n() > 1) %>%
  slice(-1) %>%
  ungroup()

df <- df %>%
  group_by(sample_location, date_collected) %>%
  slice(1) %>%
  ungroup()

# Add copies_per_day_per_person from ww_data_all.csv:
df_sars <- read_csv("datasets/ww_data_all.csv") %>%
  mutate(
    SampleLocation = as.character(SampleLocation),
    Collected = as.Date(Collected),
    copies_per_day_per_person = as.numeric(copies_per_day_per_person)
  ) %>%
  select(SampleLocation, Collected, copies_per_day_per_person)

df <- df %>%
  mutate(
    sample_location = as.character(sample_location),
    date_collected = as.Date(date_collected)
  ) %>%
  left_join(
    df_sars,
    by = c(
      "sample_location" = "SampleLocation",
      "date_collected"  = "Collected"
    )
  )
cat("Rows with missing copies_per_day_per_person:",
    sum(is.na(df$copies_per_day_per_person)), "\n")





corrected
duplicates_removed
sites_removed

df <- df %>%
  filter(
    !is.na(sars_gcl),
    !is.na(pmmov_gcl),
    !is.na(date_collected),
    !is.na(copies_per_day_per_person)
  )


write_csv(df, "datasets/WastewaterResultsEntryPMMoV_cleaned.csv")
