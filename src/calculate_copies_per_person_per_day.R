library(tidyverse)
library(lubridate)


# Creates a new column in WastewaterResultsEntryPMMoV_normalized.csv that contain copies_per_day_per_person.
# It is obtained by joining the copies_per_day_per_person in ww_data_all.csv.


df_ppmov <- read_csv("datasets/WastewaterResultsEntryPMMoV_normalized.csv")
df_sars  <- read_csv("datasets/ww_data_all.csv")

df_ppmov <- df_ppmov %>%
  mutate(
    sample_location = as.character(sample_location),
    sars_gcl = as.numeric(sars_gcl),
    date_collected = as.Date(date_collected)
  )
df_sars <- df_sars %>%
  mutate(
    SampleLocation = as.character(SampleLocation),
    sars_gcl = as.numeric(sars_gcl),
    Collected = as.Date(Collected)
  )


# Store original PMMoV column names
pmmov_cols <- names(df_ppmov)

# Exact join on location + date
df_joined <- df_ppmov %>%
  left_join(
    df_sars,
    by = c(
      "sample_location" = "SampleLocation",
      "date_collected" = "Collected"
    )
  )

# Apply SARS tolerance and keep closest match
df_matched <- df_joined %>%
  filter(abs(sars_gcl.x - sars_gcl.y) <= 1 | is.na(sars_gcl.y)) %>%
  group_by(sample_location, sars_gcl.x, date_collected) %>%
  mutate(sars_diff = abs(sars_gcl.x - sars_gcl.y)) %>%
  arrange(sars_diff) %>%
  slice(1) %>%
  ungroup() %>%
  mutate(
    copies_per_day_per_person = df_sars$copies_per_day_per_person[match(paste(sample_location, date_collected), paste(df_sars$SampleLocation, df_sars$Collected))]
  )
df_matched <- df_matched %>%
  rename(
    sars_gcl = sars_gcl.x
  )


df_ppmov_final <- df_matched %>%
  select(all_of(pmmov_cols), copies_per_day_per_person)


df_unmatched <- df_ppmov_final %>%
  filter(is.na(copies_per_day_per_person))


cat("Total rows:", nrow(df_ppmov_final), "\n")
cat("Matched rows:",
    sum(!is.na(df_ppmov_final$copies_per_day_per_person)), "\n")
cat("Unmatched rows:",
    nrow(df_unmatched), "\n")


df_ppmov_clean <- df_ppmov_final %>%
  filter(
    !is.na(sars_gcl),
    !is.na(pmmov_gcl),
    !is.na(date_collected),
    !is.na(copies_per_day_per_person)
  )

# Save outputs
write_csv(
  df_ppmov_clean,
  "datasets/WastewaterResultsEntryPMMoV_normalized_final.csv"
)