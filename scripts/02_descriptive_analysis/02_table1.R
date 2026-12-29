# Baseline characteristics table
# X. Peng
#
# This script creates a baseline characteristics table
# by study group.

# Libraries ----
library(tidyverse)
library(readxl)
library(tableone)

# Open data ----
## Anthropometry
anthropometry_clean <- readRDS( "data/processed_data/01_body_weight/anthropometry/anthropometry_clean.RDS" )
daily_bp <- readRDS( "data/processed_data/02_blood_pressure/daily_blood_pressure_clean.RDS" )
finapres_all <- readRDS("data/processed_data/03_finapress/finapres_final_results.RDS")
tewl_clean <- readRDS( "data/processed_data/04_tewameter/tewl_clean.RDS" )
liquid_balance_clean <- readRDS( "data/processed_data/08_intake/liquid_balance_clean.RDS" ) 
nutrition_clean <- readRDS( "data/processed_data/08_intake/nutrition_clean.RDS" )
pv_clean <- readRDS( "data/processed_data/06_plasma_volume/plasma_volume_clean.RDS" )

# Output directory ----
table_output_dir <- "results/02_descriptive_analysis/tables" 
dir.create( table_output_dir, recursive = TRUE, showWarnings = FALSE )

# Prepare baseline data ----
## Anthropometry
str(anthropometry_clean)
anthropometry_clean |> count(ID) |> filter(n > 1)
anthropometry_baseline <- anthropometry_clean |>
  mutate(
    bmi = weight_kg / (height_cm / 100)^2
  ) |>
  select( ID, Group, age_years, height_cm, weight_kg, bmi )

summary(anthropometry_baseline)

## Blood pressure and heart rate
bp_bdc <- daily_bp |> filter(Day %in% 1:14)
names(bp_bdc)
# Define special study days
diet_days <- c(6, 8, 14)  # BDC -9, -7, -1
exercise_days <- c(1, 7, 12, 14) # BDC -14, -8, -3, -1
special_days <- union(diet_days, exercise_days)

bp_long <- bp_bdc |>
  pivot_longer(
    cols = starts_with(
      c("SBP_", "DBP_", "MAP_", "HR_") ),
    names_to = c("outcome", ".value"),
    names_sep = "_" )
bp_long |>count(outcome)

bp_person <- bp_long |>
  group_by(ID, Group, outcome) |>
  summarise(
    Daily = mean(daily),
    B1 = mean(daily[!Day %in% diet_days]),
    B2 = mean(daily[!Day %in% exercise_days]),
    B3 = mean(daily[!Day %in% special_days]),
    AM = mean(AM),
    PM = mean(PM),
    .groups = "drop"
  )
bp_person |>print(n = 12)

# Calculate individual differences from the reference method
bp_compare <- bp_person |>
  mutate(
    reference =  Daily
  ) |>
  pivot_longer(
    cols = c(Daily, B1, B2, B3, AM, PM),
    names_to = "method",
    values_to = "value"
  ) |>
  mutate(difference = value - reference)

bp_compare |> filter( ID == "BRACE_A", outcome == "SBP" )

dim(bp_compare)

bp_summary <- bind_rows(
  bp_compare,
  bp_compare |>
    mutate(Group = "Overall")
) |>mutate(
  method = factor(
    method,
    levels = c("Daily", "B1", "B2", "B3", "AM", "PM")
  )
) |>
  group_by(Group, method, outcome) |>
  summarise(
    n = n_distinct(ID),

    avg = mean(value),
    sd_value = sd(value),

    mean_diff = mean(difference),
    sd_diff = sd(difference),
    min_diff = min(difference),
    max_diff = max(difference),

    n_lower = sum(difference < 0),
    n_higher = sum(difference > 0),

    .groups = "drop"
  )

# Create a comparison table of baseline values
bp_table_a <- bp_summary |>
  mutate(
    result = sprintf("%.2f (%.2f)", avg, sd_value)
  ) |>
  select(
    Group, method, n, outcome, result
  ) |>
  pivot_wider(
    names_from = outcome,
    values_from = result
  ) |>
  select(
    Group, method, n, SBP, DBP, MAP, HR
  )

bp_table_a |>filter(Group == "Overall")

# Create a comparison table of individual differences
bp_table_b <- bp_summary |>
  filter(method != "Daily") |>
  select(
    Group, method, outcome, n,
    mean_diff, sd_diff,
    min_diff, max_diff,
    n_lower, n_higher
  ) |>
  mutate(
    across(
      mean_diff:max_diff,
      ~ round(.x, 2)
    )
  )
bp_table_b |> filter( Group == "Overall", method == "AM" )

# Summarise mean differences across baseline definitions
bp_discussion <- bp_table_b |>
  filter(Group == "Overall") |>
  select(
    method, outcome, mean_diff
  ) |>
  pivot_wider(
    names_from = outcome,
    values_from = mean_diff
  ) |>
  select(
    method, SBP, DBP, MAP, HR
  ) |>
  arrange(
    match(method, c("B1", "B2", "B3", "AM", "PM"))
  )

bp_discussion

bp_table_b |>
  filter(
    Group == "Overall",
    outcome == "HR"
  ) |>
  print(width = Inf)
# Select baseline definition for Table 1
# Provisional definition pending discussion with teams
baseline_method <- "AM"
bp_baseline <- bp_compare |>
  filter(method == baseline_method) |>
  select(ID, Group, outcome, value) |>
  pivot_wider(
    names_from = outcome,
    values_from = value
  )
bp_baseline |>
  print(n = Inf)
## Hemodynamic parameters ----
finapres_all |>count(Measurement)
# Define hemodynamic variables
hemo_variables <- c( "SVI_ml_m_2", "CI_l_min_m_2", "SVRI_mmHg_s_ml_m_2" )

# Extract baseline measurements
fina_bdc<- finapres_all |>
  filter(
    Day %in% c(3, 9),
    Measurement %in% hemo_variables ) |>
  select(
    ID, Group, StudyDay, Day,
    Measurement, Mean)

# Check available baseline measurements
fina_bdc |>
  group_by(StudyDay, Measurement) |>
  summarise(
    n_total = n(),
    n_valid = sum(is.finite(Mean)),
    n_missing = sum(is.na(Mean)),
    .groups = "drop"
  )
# Calculate individual baseline hemodynamic values
fina_baseline <- fina_bdc |>
  filter(is.finite(Mean)) |>
  group_by(ID, Group, Measurement) |>
  summarise(
    value = mean(Mean),
    .groups = "drop"
  ) |>
  pivot_wider(
    names_from = Measurement,
    values_from = value
  ) 
fina_baseline |>print(n = Inf)

summary(fina_baseline)
## Plasma volume ----
pv_baseline <- pv_clean |> filter(Phase == "BDC") |> select(ID, Group, pv_ml, bv_ml, hb_g_dl, hct_pct)

## TEWL ----
# Extract baseline TEWL measurements
tewl_bdc <- tewl_clean |>
  filter(Day %in% c(3, 9)) |>
  select( ID, Group, StudyDay, Day, daily_mean )

tewl_baseline <- tewl_bdc |>
  filter(is.finite(daily_mean)) |>
  group_by(ID, Group) |>
  summarise( TEWL = mean(daily_mean), .groups = "drop" )

summary(tewl_baseline)

## Urine output ----
urine_bdc <- liquid_balance_clean |>
  filter(Day %in% 1:14) |>
  select(
    ID, Group, StudyDay, Day,
    urine_output_g, comments
  )
# Check missing values and daily records
urine_bdc |>
  count(ID)

summary(urine_bdc$urine_output_g)

# Review collection-related comments
urine_bdc |>
  filter(!is.na(comments)) |>
  count(StudyDay, comments) |>
  print(n = Inf, width = Inf)

# Calculate individual baseline urine output
urine_baseline <- urine_bdc |>
  filter(is.finite(urine_output_g)) |>
  group_by(ID, Group) |>
  summarise(
    urine_g_day = mean(urine_output_g),
    .groups = "drop"
  )

summary(urine_baseline)
## Sodium intake----
# Check baseline sodium intake by diet type
nutrition_clean |>
  filter(Day %in% 1:14) |>
  group_by(special_diet) |>
  summarise( n_total = n(), n_missing = sum(is.na(sodium_mg)), .groups = "drop" )
# Calculate daily sodium intake
sodium_bdc <- nutrition_clean |>
  filter(Day %in% 1:14) |>
  group_by(ID, Group, Day, special_diet) |>
  summarise(
    sodium_day = sum(sodium_mg),
    .groups = "drop"
  )

sodium_bdc |>
  filter(is.na(sodium_day)) |>
  count(Day, special_diet)

# Calculate individual baseline sodium intake
sodium_baseline <- sodium_bdc |>
  filter(is.finite(sodium_day)) |>
  group_by(ID, Group) |>
  summarise(
    sodium_mg_day = mean(sodium_day),
    .groups = "drop"
  )

summary(sodium_baseline)

# Merge baseline data ----
baseline_data <- list(
  anthropometry_baseline,
  bp_baseline,
  fina_baseline,
  pv_baseline,
  tewl_baseline,
  urine_baseline,
  sodium_baseline
) |>
  reduce(
    left_join,
    by = c("ID", "Group"),
    relationship = "one-to-one"
  )

# Check data ----
dim(baseline_data)
names(baseline_data)
baseline_data |>count(Group)

# Check duplicate participants
baseline_data |>count(ID) |>filter(n > 1)

# Check missing values
colSums(is.na(baseline_data))

# Review descriptive statistics
summary(baseline_data)

# Create Table 1 ----
# Define variable labels and units
table1_labels <- c(

  # Anthropometry
  age_years = "Age (years)",
  height_cm = "Height (cm)",
  weight_kg = "Weight (kg)",
  bmi = "Body mass index (kg/m²)",

  # Blood pressure and heart rate
  SBP = "Morning systolic blood pressure (mmHg)",
  DBP = "Morning diastolic blood pressure (mmHg)",
  MAP = "Morning mean arterial pressure (mmHg)",
  HR = "Morning heart rate (beats/min)",

  # Hemodynamic parameters
  SVI_ml_m_2 = "Stroke volume index (mL/m²)",
  CI_l_min_m_2 = "Cardiac index (L/min/m²)",
  SVRI_mmHg_s_ml_m_2 = "Systemic vascular resistance index (mmHg·s·m²/mL)",

  # Blood and plasma volume
  pv_ml = "Plasma volume (mL)",
  bv_ml = "Blood volume (mL)",
  hb_g_dl = "Hemoglobin (g/dL)",
  hct_pct = "Hematocrit (%)",

  # Skin water loss
  TEWL = "Transepidermal water loss (g/m²/h)",

  # Fluid and sodium balance
  urine_g_day = "Urine output (g/day)",
  sodium_mg_day = "Dietary sodium intake (mg/day)"
)

# Define group order and labels
table1_data <- baseline_data |>
  mutate(
    Group = factor(
      Group,
      levels = c(
        "Control",
        "Exercise",
        "Exercise_Gravity"
      ),
      labels = c(
        "Control",
        "Exercise",
        "Exercise + AG" ) ) )

# Create baseline characteristics table
table1 <- CreateTableOne(
  vars = names(table1_labels),
  strata = "Group",
  data = table1_data,
  addOverall = TRUE,
  test = FALSE
)
print(
  table1,
  contDigits = 2,
  noSpaces = TRUE
)

# Convert Table 1 to a data frame
table1_output <- print(
  table1,
  contDigits = 2,
  noSpaces = TRUE,
  explain = FALSE,
  printToggle = FALSE
) |>
  as.data.frame() |>
  rownames_to_column("Characteristic")

# Apply variable labels
label_lookup <- c(
  n = "Participants, n",
  table1_labels
)

table1_output <- table1_output |>
  mutate(
    Characteristic = unname(
      label_lookup[Characteristic]
    )
  )

print(table1_output)

# Save results ----
## Individual baseline data 
saveRDS( baseline_data, file.path( table_output_dir, "baseline_data.RDS" ) )
## Baseline characteristics
write_csv( table1_output, file.path( table_output_dir, "table1_baseline_characteristics.csv" ) ) 
saveRDS( table1_output, file.path( table_output_dir, "table1_baseline_characteristics.RDS" ) )
