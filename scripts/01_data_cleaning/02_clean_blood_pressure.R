# Daily blood pressure data cleaning
# This script processes daily blood pressure and heart rate measurements from C1 and C2.
# Calculate the mean of readings
# Use both readings when two valid readings are available.｜Use the last two readings when three are available.
# X. Peng

# Libraries ----
library(tidyverse)
library(readxl)

# Output ----
bp_output_dir <- "data/processed_data/02_blood_pressure"
dir.create(bp_output_dir, recursive = TRUE, showWarnings = FALSE)

#Open data  ----
lookup_clean <- readRDS("data/processed_data/lookup/lookup_table.RDS") 
bp_daily_C1 <- read_excel(file.path("data/Original_data/01 - GENERAL DATA/07 - VITAL SIGNS","BRACE_GEN_VITAL-SIGNS_ALLC1.xlsx"),
  sheet = "original data")

bp_daily_C2 <- read_excel(file.path("data/Original_data/01 - GENERAL DATA/07 - VITAL SIGNS","BRACE_GEN_VITAL-SIGNS_ALLC2.xlsx"),
  na = c("", "NA", "ND"))

str(bp_daily_C1)
str(bp_daily_C2)

# Clean C1 ----

# Morning measurements
bp_c1_am <- bp_daily_C1 |>
  select(
    Subject = Record,
    Stage = `Event Name`,
    DateTime = `Date - Heure - Première prise de constantes`,

    SBP_1 = `Systolic PA (mmHg):`,
    DBP_1 = `Diastolic PA (mmHg):`,
    MAP_1 = `PA moyenne - Mean BP (mmHg)`,
    HR_1 = `Rythme Cardiaque - Heart Rate (bpm):`,

    SBP_2 = `Systolic PA (mmHg):_1`,
    DBP_2 = `Diastolic PA (mmHg):_2`,
    MAP_2 = `PA moyenne - Mean BP (mmHg)_3`,
    HR_2 = `Rythme Cardiaque - Heart Rate (bpm):_4`,

    SBP_3 = `Systolic PA (mmHg):_5`,
    DBP_3 = `Diastolic PA (mmHg):_6`,
    MAP_3 = `PA moyenne - Mean BP (mmHg)_7`,
    HR_3 = `Rythme Cardiaque - Heart Rate (bpm):_8`
  )

# Evening measurements
bp_c1_pm <- bp_daily_C1 |>
  select(
    Subject = Record,
    Stage = `Event Name`,
    DateTime = `Date - Heure - 1ere prise de constantes`,

    SBP_1 = `Systolic PA (mmHg):_10`,
    DBP_1 = `Diastolic PA (mmHg):_11`,
    MAP_1 = `PA moyenne - Mean BP (mmHg)_12`,
    HR_1 = `Rythme Cardiaque - Heart Rate (bpm):_13`,

    SBP_2 = `Systolic PA (mmHg):_15`,
    DBP_2 = `Diastolic PA (mmHg):_14`,
    MAP_2 = `PA moyenne - Mean BP (mmHg)_16`,
    HR_2 = `Rythme Cardiaque - Heart Rate (bpm):_17`,

    SBP_3 = `Systolic PA (mmHg):_18`,
    DBP_3 = `Diastolic PA (mmHg):_19`,
    MAP_3 = `PA moyenne - Mean BP (mmHg)_20`,
    HR_3 = `Rythme Cardiaque - Heart Rate (bpm):_21`
  )

bp_c1_clean <- bind_rows(AM = bp_c1_am,PM = bp_c1_pm,.id = "Period") |>
  mutate(Stage = str_extract(Stage, "^[^ ]+") )

str(bp_c1_clean)
dim(bp_c1_clean)

# Clean C2 ----
bp_c2_clean <- bp_daily_C2 |>
  select(
    Subject = `Volunteer ID`,
    Stage = `Event Name`,
    DateTime = `Date - Heure - 1ere prise de constantes`,

    SBP_1 = `Systolic PA (mmHg)`,
    DBP_1 = `Diastolic PA (mmHg)`,
    MAP_1 = `PA moyenne - Mean BP (mmHg)`,
    HR_1 = `Rythme Cardiaque - Heart Rate (bpm)`,

    SBP_2 = `Systolic PA (mmHg) 2`,
    DBP_2 = `Diastolic PA (mmHg) 2`,
    MAP_2 = `PA moyenne - Mean BP (mmHg) 2`,
    HR_2 = `Rythme Cardiaque - Heart Rate (bpm) 2`,

    SBP_3 = `Systolic PA (mmHg) 3`,
    DBP_3 = `Diastolic PA (mmHg) 3`,
    MAP_3 = `PA moyenne - Mean BP (mmHg) 3`,
    HR_3 = `Rythme Cardiaque - Heart Rate (bpm) 3`
  ) |>
  mutate(
  Period = if_else(hour(DateTime) < 12, "AM", "PM")
)

str(bp_c2_clean)
dim(bp_c2_clean)
# Combine C1 and C2 ----
bp_clean <- bind_rows(bp_c1_clean, bp_c2_clean)
str(bp_clean)
dim(bp_clean)
colSums(is.na(bp_clean))

# Check missing periods and duplicate sessions ----
bp_clean |> filter(is.na(Period))#O HDT10;P	HDT49

# Average available readings within each session ----
bp_readings <- bp_clean |>
  filter(!is.na(Period)) |>
  pivot_longer(
    SBP_1:HR_3,
    names_to = c(".value", "reading"),
    names_sep = "_"
  ) |>
  arrange(Subject, Stage, Period, reading) |>
  mutate(
    valid_bp = is.finite(SBP) &
      is.finite(DBP) &
      SBP > DBP
  )
# Average valid readings within each session ----

mean_available <- function(x) {
  if (all(is.na(x))) NA_real_ else mean(x, na.rm = TRUE)
}

bp_period <- bp_readings |>
  group_by(Subject, Stage, Period) |>
  summarise(
    across(
      c(SBP, DBP, MAP),
      ~ mean_available(tail(.x[valid_bp], 2))
    ),
    HR = mean_available(HR),
    .groups = "drop"
  )

# Combine morning and evening measurements ----
bp_daily <- bp_period |>
  pivot_wider(
    names_from = Period,
    values_from = c(SBP, DBP, MAP, HR) )

colSums(is.na(bp_daily))
# Calculate daily means ----
bp_daily <- bp_daily |>
  mutate(
    SBP_daily = rowMeans(pick(SBP_AM, SBP_PM), na.rm = TRUE),
    DBP_daily = rowMeans(pick(DBP_AM, DBP_PM), na.rm = TRUE),
    MAP_daily = rowMeans(pick(MAP_AM, MAP_PM), na.rm = TRUE),
    HR_daily = rowMeans(pick(HR_AM, HR_PM), na.rm = TRUE),
    across(ends_with("_daily"), ~ na_if(.x, NaN)))


# Match with lookup table ----
bp_daily_clean <- lookup_clean |>
  left_join(
    bp_daily,
    by = c("Subject", "Stage"),
    relationship = "one-to-one"
  ) |>
  arrange(ID, Day) |>
  select(
    ID, StudyDay, Day, Group,
    ends_with("_AM"),
    ends_with("_PM"),
    ends_with("_daily")
  )

# Check merged data ----
str(bp_daily_clean)
dim(bp_daily_clean)
colSums(is.na(bp_daily_clean))

# Save ----
saveRDS( bp_clean, file.path(bp_output_dir, "bp_readings_raw.RDS") )## Individual readings before averaging
write_csv(bp_daily_clean,file.path(bp_output_dir, "daily_blood_pressure_clean.csv"))
saveRDS(bp_daily_clean,file.path(bp_output_dir, "daily_blood_pressure_clean.RDS"))
