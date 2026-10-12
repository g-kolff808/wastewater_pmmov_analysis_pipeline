library(tidyverse)
library(lubridate)

#The following script takes the Lab KSC WastewaterResultsEntryPMMoV dataset and remove trailing commas, tidy column names and convert invalid values to NA.
#Also replace decimal commas with "." (although non decimal commas were spotted), and saves it in a new file with formatted dates in YYYY-MM-DD.
#Warnings about introducing NAs by coercion are normal.

raw_lines <- read_lines("datasets/WastewaterResultsEntryPMMoV.csv")
raw_lines <- gsub(",+$", "", raw_lines)

temp <- tempfile(fileext = ".csv")
writeLines(raw_lines, temp)

df <- read_csv(temp, col_types = cols(.default = "c"))

df <- df %>%
  rename(
    lab = Lab,
    sample_no = SampleNo,
    sars_gcl = `SARS-CoV-2_GC/L`,
    pmmov_gcl = `PMMoV_GC/L`,
    sample_location = Sample_Location,
    date_collected = Date_Collected
  ) %>%
  mutate(
    sars_gcl      = as.numeric(str_replace_all(sars_gcl, ",", ".")),
    pmmov_gcl     = as.numeric(str_replace_all(pmmov_gcl, ",", ".")),
    date_collected = dmy(date_collected)
  )

write_csv(df, "datasets/WastewaterResultsEntryPMMoV_standardized.csv")


  
  