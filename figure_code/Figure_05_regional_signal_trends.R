# Regional data coverage grid (board Fig 5)

library(tidyverse)
library(lubridate)
source("config.R")
DATA <- "datasets"

# ---- read ----------------------------------------------------------------

cases_reg <- read_csv(file.path(DATA, "cases_regional.csv"),   show_col_types = FALSE)
hosp      <- read_csv(file.path(DATA, "hospitalizations.csv"), show_col_types = FALSE)
ww        <- read_csv(file.path(DATA, "WastewaterResultsEntryPMMoV_normalized.csv"),
                      show_col_types = FALSE)
sites     <- read_csv(file.path(DATA, "sites.csv"), show_col_types = FALSE)

regions_keep <- c(
  "Auckland", "Bay of Plenty", "Canterbury", "Manawatu-Whanganui",
  "Northland", "Otago", "Taranaki", "Waikato", "Wellington"
)

iso_week_end <- function(d) floor_date(d, unit = "week", week_start = 1) + days(6)

# ---- outcomes ------------------------------------------------------------

cases_w <- cases_reg %>%
  filter(Region %in% regions_keep) %>%
  transmute(region = Region, week_end_date, value = case_7d_avg,
            measure = "Reported cases")

hosp_w <- hosp %>%
  filter(region %in% regions_keep) %>%
  mutate(week_end_date = iso_week_end(date)) %>%
  group_by(region, week_end_date) %>%
  summarise(value = mean(hospitalizations, na.rm = TRUE), .groups = "drop") %>%
  mutate(measure = "Hospitalisations")

outcomes <- bind_rows(cases_w, hosp_w) %>%
  filter(is.finite(value), value > 0) %>%
  mutate(region = factor(region, levels = regions_keep))

# ---- site counts ---------------------------------------------------------

# 0 and 500 GC/L are reporting codes, not measured concentrations. 500 GC/L lowest detection value. 

site_counts <- ww %>%
  filter(sars_gcl > 500) %>%
  left_join(sites %>% select(SampleLocation, Region),
            by = c("sample_location" = "SampleLocation")) %>%
  filter(Region %in% regions_keep) %>%
  group_by(region = Region) %>%
  summarise(n_sites = n_distinct(sample_location), .groups = "drop") %>%
  mutate(region = factor(region, levels = regions_keep),
         label   = paste0(n_sites, " sites"))

# place the annotation top-left of each panel
ann <- site_counts %>%
  mutate(week_end_date = min(outcomes$week_end_date, na.rm = TRUE),
         value = max(outcomes$value, na.rm = TRUE))

# ---- plot ----------------------------------------------------------------

x_start <- as.Date("2022-01-01")
x_end   <- as.Date("2024-06-30") 

p <- ggplot(outcomes, aes(x = week_end_date, y = value, colour = measure)) +
  geom_line(linewidth = 0.6) +
  geom_text(data = ann, aes(label = label), colour = "grey30",
            hjust = 0, vjust = 1, size = 3, inherit.aes = TRUE,
            show.legend = FALSE) +
  facet_wrap(~ region, ncol = 3) +
  scale_x_date(limits = c(x_start, x_end)) +
  scale_y_log10(labels = scales::label_number()) +
  scale_colour_manual(values = c("Reported cases"   = "goldenrod3",
                                 "Hospitalisations" = "firebrick")) +
  labs(x = NULL, y = "Weekly mean (log scale)", colour = NULL) +
  theme_bw() +
  theme(
    legend.position  = "bottom",
    strip.background = element_rect(fill = "grey95"),
    panel.grid.minor = element_blank()
  )


ggsave(file.path(figure_dir, "figure_05_regional_data_grid.png"), p)

       