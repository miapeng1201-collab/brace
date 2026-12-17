# Prepare the study lookup table
# X. Peng
# Create standard identifiers, group labels, study days, and dates.
# Run this script before the other data-cleaning scripts.

# Libraries ----
library(tidyverse)
library(readxl)

# Output directory ----
lookup_output_dir <- "data/processed_data/lookup"
dir.create(lookup_output_dir, recursive = TRUE, showWarnings = FALSE)

# Open data ----
lookup <- read_excel(file.path(lookup_output_dir, "BRACE_subject_group_stage_day_lookup.xlsx"))

# Prepare lookup information ----
lookup_clean <- lookup |>filter(Stage != "BDC-15")|>
  transmute(
    ID = str_c("BRACE_", Subject),
    StudyDay = case_when(
      str_detect(stage_key, "BDC") ~ str_replace(stage_key, "BDC", "Baseline_min"),
      str_detect(stage_key, "HDT") ~ str_replace(stage_key, "HDT", "Intervention_"),
      str_detect(stage_key, "R") ~ str_replace(stage_key, "R", "Recovery_")
    ),
    Group = case_when(
      Group == "ExAG" ~ "Exercise_Gravity",
      Group == "Ex" ~ "Exercise",
      TRUE ~ Group
    ), 
    Day,
    Date = as.Date(Date),
    across(c(ID, Subject, Group), as.factor),
    across(c(Stage, stage_key, StudyDay),~ fct_reorder(.x, Day)),
  ) 

names(lookup_clean)
# Save ----
write_csv(lookup_clean, file.path(lookup_output_dir, "lookup_table.csv"))
saveRDS(lookup_clean, file.path(lookup_output_dir, "lookup_table.RDS"))
