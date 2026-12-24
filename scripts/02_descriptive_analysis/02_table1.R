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
# Open data ----

## Anthropometry
anthropometry_clean <- readRDS( "data/processed_data/01_body_weight/anthropometry/anthropometry_clean.RDS" )

daily_bp <- readRDS( "data/processed_data/02_blood_pressure/daily_blood_pressure_clean.RDS" )

finapres_all <- readRDS("data/processed_data/03_finapress/finapres_final_results.RDS")

tewl_clean <- readRDS( "data/processed_data/04_tewameter/tewl_clean.RDS" )

liquid_balance_clean <- readRDS( "data/processed_data/08_intake/liquid_balance_clean.RDS" ) 

nutrition_clean <- readRDS( "data/processed_data/08_intake/nutrition_clean.RDS" )

pv_raw <- read_excel(
  "data/Original_data/02 - PLASMA VOLUME/EXPERT GROUP PROCESSED DATA/BRACE_BSM_PV_ALL_EXPERT-GROUP-PROCESSED-DATA.xlsx",
  sheet = "Blad2",
  range = "A1:F30",
  col_names = FALSE,
  col_types = "text"
)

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
## Special diet days
bp_long <- bp_bdc |>
  pivot_longer(
    cols = starts_with(
      c("SBP_", "DBP_", "MAP_", "HR_")
    ),
    names_to = c("outcome", ".value"),
    names_sep = "_" )
bp_long |>count(outcome)

bp_person <- bp_long |>
  group_by(ID, Group, outcome) |>
  summarise(
    Daily = mean(daily),
    AM = mean(AM),
    PM = mean(PM),
    .groups = "drop")

bp_person |>
  print(n = 12)

dim(bp_person)

# Calculate individual differences from the reference method
bp_compare <- bp_person |>
  mutate(
    reference =  Daily
  ) |>
  pivot_longer(
    cols = c( Daily,AM, PM),
    names_to = "method",
    values_to = "value"
  ) |>
  mutate(
    difference = value - reference
  )

bp_compare |>
  filter(
    ID == "BRACE_A",
    outcome == "SBP"
  )

dim(bp_compare)

bp_summary <- bind_rows(
  bp_compare,
  bp_compare |>
    mutate(Group = "Overall")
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
bp_table_b |>
  filter(
    Group == "Overall",
    method == "C"
  )



## Hemodynamic parameters

## Plasma volume

## TEWL

## Urine output

## Sodium intake


# Merge baseline data ----


# Check data ----


# Create Table 1 ----


# Save results ----