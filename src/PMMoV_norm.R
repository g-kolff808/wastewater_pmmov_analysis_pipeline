library(tidyverse)

df <- read.csv("datasets/WastewaterResultsEntryPMMoV_qcd.csv")

df <- df %>%
  mutate(
    sars_gcl = as.numeric(sars_gcl),
    pmmov_gcl = as.numeric(pmmov_gcl)
         )

# Remove ND values (0 GC/L) and keep LOQ values (500 GC/L)

df <- df %>%
  filter(sars_gcl != 0,
         sars_gcl != 500)

# The PMMoV normalization of SARS-CoV-2 by getting the ratio of the values of the colummns beween sars_gcl_imputed and pmmov_gcl, then applying a scaling factor of 1e5
# The resulting dataset written to an updated csv file.

df <- df %>%
  mutate(
    pmmov_normalized_sars_gcl = (sars_gcl / pmmov_gcl) * 1e5
    )

write_csv(df, "datasets/WastewaterResultsEntryPMMoV_normalized.csv")
