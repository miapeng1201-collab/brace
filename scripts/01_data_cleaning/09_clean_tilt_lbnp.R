# Tilt + LBNP tolerance data cleaning
# X. Peng
# Purpose:
# Prepare paired tilt tolerance measurements (minutes) at BDC-3 and R+0.
#
# Workflow:
# Read the visit lookup table and the Tilt Tolerance worksheet.
# Match Pre and Post to BDC-3 and R+0 by participant and study day.
# Save one row per participant and visit.

# Libraries ----
library(tidyverse)
library(readxl)

# Output directories ----
tilt_lbnp_output_dir <- "data/processed_data/09_tilt_lbnp"
dir.create(tilt_lbnp_output_dir, recursive = TRUE, showWarnings = FALSE)

# Open data ----
lookup_clean <- readRDS("data/processed_data/lookup/lookup_table.RDS")
tilt_lbnp_raw <- read_excel(
  "data/Original_data/07 - TTLBNP/BRACE_BSM_TTLBNP_ALL_EXPERT-GROUP-PROCESSED-DATA.xlsx",
  sheet = "Tilt Tolerance",
  range = cell_cols("A:D")
)

# Both tests were scheduled around 09:30, about two hours after breakfast.
# R+0 was the first upright test after HDT. Individual start times are unavailable.
visits <- lookup_clean |>
  filter(Stage %in% c("BDC-3", "R+0")) |>
  select(ID, Group, StudyDay, Stage, stage_key, Date)

# Match tolerance measurements to study visits ----
tolerance <- tilt_lbnp_raw |>
  mutate(
    ID = paste0("BRACE_", Participant),
    StudyDay = recode(Time, Pre = "Baseline_min3", Post = "Recovery_0")
  ) |>
  select(-Time) |>
  left_join(visits, by = c("ID", "StudyDay"), relationship = "one-to-one")

# Save clean tolerance data ----
write_csv(tolerance, file.path(tilt_lbnp_output_dir, "tilt_lbnp_clean.csv"))
saveRDS(tolerance, file.path(tilt_lbnp_output_dir, "tilt_lbnp_clean.RDS"))

