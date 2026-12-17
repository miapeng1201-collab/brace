# Body weight data cleaning: daily weight, DEXA, MRI muscle and anthropometry baseline
# X. Peng
#
# This script processes three body-weight/body-composition data sources:
# 1. Daily body weight
# 2. DEXA body composition
# 3. MRI thigh muscle
# 4. processes baseline age, height, and weight data collected at BDC-14.
# Workflow:
# raw data -> source-specific clean tables -> lookup-matched tables
# Bit more details
# Raw data in data/Original_data/ are read only and never modified.

# Libraries ----
library(tidyverse)
library(readxl)

# Output ----
processed_dir <- "data/processed_data/01body_weight"
daily_output_dir <- file.path(processed_dir, "daily_body_weight")
dexa_output_dir <- file.path(processed_dir, "dexa_body_composition")
mri_output_dir <- file.path(processed_dir, "mri_muscle")
anthropometry_output_dir <- file.path(processed_dir, "anthropometry")

dir.create(daily_output_dir, recursive = TRUE, showWarnings = FALSE)
dir.create(dexa_output_dir, recursive = TRUE, showWarnings = FALSE)
dir.create(mri_output_dir, recursive = TRUE, showWarnings = FALSE)
dir.create(anthropometry_output_dir, recursive = TRUE, showWarnings = FALSE)

## Open data ##
lookup_clean <- readRDS("data/processed_data/lookup/lookup_table.RDS")
daily_c1 <- read_excel("data/Original_data/01 - GENERAL DATA/03 - BODY WEIGHT/BRACE_GEN_BODY-WEIGHT_ALLC1.xlsx")
daily_c2 <- read_excel("data/Original_data/01 - GENERAL DATA/03 - BODY WEIGHT/BRACE_GEN_BODY-WEIGHT_ALLC2.xlsx")
dexa <- read_excel("data/Original_data/05 - METABOLISM/01 - RMR & DEXA BODY COMPOSITION/RAW DATA/BRACE_BSM_DEXA_BODYCOMP_ALL.xlsx")
mri <- read_excel("data/Original_data/05 - METABOLISM/02 - MRI MUSCLE/RAW DATA/BRACE_BSM_MRI_MUSCLE_ALL.xlsx")
anthropometry <- read_excel("data/Original_data/01 - GENERAL DATA/01 - ANTHROMORPHOMETRY/BRACE_GEN_SUB-CHARACTERITICS_ALLC1.xlsx")

# Daily body weight ----
daily_bw_clean <- bind_rows(
  daily_c1 |>
    select(
      Subject = Record,
      DateTime = `Date - Heure - Première prise de constantes`,
      daily_body_weight_kg = `Poids - Weight (Kg):`
    ),
  daily_c2 |>
    select(
      Subject = `Volunteer ID`,
      DateTime = `Date et heure - Date and Time`,
      daily_body_weight_kg = `Poids - Weight (Kg)`
    )
) |>
  mutate(
    Date = as.Date(DateTime),
    daily_body_weight_kg = as.numeric(
      na_if(daily_body_weight_kg, "ND")
    ))

# Match with lookup table
daily_bw_merged <- lookup_clean |>
  left_join(
    daily_bw_clean,
    by = c("Subject", "Date"),
    na_matches = "never",
    relationship = "one-to-one"
  ) |>
  mutate(measurement = "weighing scale") |> 
  select(ID,StudyDay,Day,Group,daily_body_weight_kg,measurement)

str(daily_bw_merged)
dim(daily_bw_merged)
daily_bw_merged |>filter(is.na(daily_body_weight_kg))#5

# DEXA body composition ----
dexa_clean <- dexa |>
  select(
    Subject = LAST_NAME,
    Date = SCAN_DATE,
    BRAIN_FAT:WBTOT_PFAT
  ) |>
  mutate(Date = as.Date(Date))

# Match with lookup table
dexa_merged <- dexa_clean |>
  left_join(
    lookup_clean,
    by = c("Subject", "Date"),
    na_matches = "never",
    relationship = "one-to-one"
  ) |> select(ID,StudyDay,Day,Group,BRAIN_FAT:WBTOT_PFAT)

# Check merged data
str(dexa_merged)
dim(dexa_merged)
colSums(is.na(dexa_merged))

# MRI thigh muscle ----
str(mri)
mri_clean <- mri |>
  select(
    Subject = subject_long,
    Stage = timepoint_long,
    total_thigh_fat_free_muscle_volume_l = `tot volume`
  ) |>
  mutate(
    Stage = recode(
      Stage,
      "PRE" = "BDC-9",
      "POST" = "HDT52"
    )
  )

# Match with lookup table
mri_merged <- mri_clean |>
  left_join(
    lookup_clean,
    by = c("Subject", "Stage"),
    na_matches = "never",
    relationship = "one-to-one"
  ) |>
  select(
    ID, StudyDay, Day, Group,
    total_thigh_fat_free_muscle_volume_l
  )

# Check merged data
str(mri_merged)
dim(mri_merged)
colSums(is.na(mri_merged))

# Anthropometry ----
# The C1 Excel file already contains C2 data.
anthropometry_clean <- anthropometry |>
  select(
    Subject = Subjects,
    age_years = `Age\n(yrs)`,
    height_cm = `Height (cm)`,
    weight_kg = `Weight (kg)`
  )|>
  left_join(
    lookup_clean |>
      filter(Stage == "BDC-14"),
    by = "Subject",
    relationship = "one-to-one"
  ) |>
  select(ID, StudyDay, Day, Group, age_years, height_cm, weight_kg)

str(anthropometry_clean)
colSums(is.na(anthropometry_clean))

#Save ----
write_csv(daily_bw_merged, file.path(daily_output_dir, "daily_body_weight_clean.csv"))
saveRDS(daily_bw_merged, file.path(daily_output_dir,"daily_body_weight_clean.RDS"))

write_csv(dexa_merged, file.path(dexa_output_dir, "dexa_clean.csv"))
saveRDS(dexa_merged, file.path(dexa_output_dir, "dexa_clean.RDS"))

write_csv(mri_clean, file.path(mri_output_dir, "body_weight_mri_clean.csv"))
saveRDS(mri_clean, file.path(mri_output_dir, "body_weight_mri_clean.RDS"))

write_csv(anthropometry_clean, file.path(anthropometry_output_dir,"anthropometry_clean.csv"))
saveRDS(anthropometry_clean, file.path(anthropometry_output_dir, "anthropometry_clean.RDS"))

