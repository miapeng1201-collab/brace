# Exploratory plots
# X. Peng



#library
library(tidyverse)


# output directory
exploratory_output_dir <- "results/02_descriptive_analysis/exploratory_plots"

dir.create(
  exploratory_output_dir,
  recursive = TRUE,
  showWarnings = FALSE
)

# Open data ##
bp_daily_clean <- readRDS(
  "data/processed_data/02_blood_pressure/daily_blood_pressure_clean.RDS"
)

lookup_clean <- readRDS(
  "data/processed_data/lookup/lookup_table.RDS"
)

names(bp_daily_clean)
bp_daily_clean$Day

#ggplot

ggplot(
bp_daily_clean,
aes(
  x=Day,
  y=systolic_day_mean,
  group=ID,
  color=Group
))

  
