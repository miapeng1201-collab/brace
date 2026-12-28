# Nutrition intake and liquid balance data cleaning
# X. Peng
#
# This script processes daily nutrition intake and liquid balance data
# Workflow:
# 1. Read and combine C1 and C2 nutrition data.
# 2. Standardize variable names and data types.
# 3. Match nutrition records with the study lookup table.
# 4. Standardize and combine C1 and C2 liquid balance data.
# 5. Calculate liquid balance as liquid intake minus urine output.
# 6. Match liquid balance records with the study lookup table.

# Outputs:
# - nutrition_clean: daily energy, macronutrient, vitamin, and mineral intake.
# - liquid_balance_clean: daily liquid intake, urine output, and liquid balance.

# Data note:
# Review the comments column before analysis（2 records on BDC-9, HDT31 and HDT57 ad libitum lunch）
# HDT30: Very-low-calorie diet (VLCD).
# Exclude incomplete liquid intake records(BDC-9: Missing liquid intake from ad libitum lunch
# BDC-7: Missing water intake during OGTT)
# Incomplete  urine collections Q, BDC-14;C, HDT18;O, BDC-14


# Libraries
library(tidyverse)
library(readxl)

#Output
intake_output_dir <- "data/processed_data/08_intake"
dir.create(intake_output_dir,recursive = TRUE,showWarnings = FALSE)

# Open data ----
intake_input_dir <- "data/Original_data/01 - GENERAL DATA/04 - NUTRITION INTAKE & LIQUID BALANCE"
nutrition_raw <- c("NUTRITION_BRACEC1", "NUTRITION_BRACEC2") |>
  map(~ read_excel( file.path(intake_input_dir, "BRACE_GEN_NUTRITION_ALL.xlsx"), sheet = .x, col_types = "text")) |>
  list_rbind()
liquid_balance_C1 <- read_excel(file.path(intake_input_dir, "BRACE_GEN_LIQUID-BALANCE_ALLC1.xlsx"))
liquid_balance_C2 <- read_excel(file.path(intake_input_dir, "BRACE_GEN_LIQUID-BALANCE_ALLC2.xlsx"))
lookup_clean <- readRDS("data/processed_data/lookup/lookup_table.RDS")

str(nutrition_raw)
# cleaned intake data. ----
nutrition_main <- nutrition_raw |>
  select(
    Subject = Subjects,
    Date,
    comments = Comments,
    adaptation = `Adaptation / Volunteer`,
    `Prescribed Energy (Kcal)`:`Zn (mg)`
  ) |>
  mutate(
    Subject = str_extract(Subject, "^[A-Z]"),
    Date = as.Date(as.numeric(Date), origin = "1899-12-30"),
    across(
      `Prescribed Energy (Kcal)`:`Zn (mg)`,
      ~ parse_number(.x, na = c("", "NA", "ND"))
    )
  ) |>
  rename(
    prescribed_energy_kcal = `Prescribed Energy (Kcal)`,
    energy_kcal = `ENER (Kcal)`,
    protein_g = `PRO (g)`,
    protein_pct_energy = `PRO (%AET)`,
    protein_g_kg_bw = `PRO (g/kgBW)`,
    carbohydrate_g = `GLU (g)`,
    carbohydrate_pct_energy = `GLU (%AET)`,
    fat_g = `LIP (g)`,
    fat_pct_energy = `LIP (%AET)`,
    saturated_fat_g = `AGsat (g)`,
    monounsaturated_fat_g = `AGmi (g)`,
    polyunsaturated_fat_g = `AGpi (g)`,
    water_g = `Eau (g)`,
    sodium_mg = `Na (mg)`,
    chloride_mg = `Cld (mg)`,
    potassium_mg = `K (mg)`,
    calcium_mg = `Ca (mg)`,
    fiber_g = `FIB (g)`,
    biotin_ug = `Biot (µg)`,
    pantothenic_acid_mg = `aPant (mg)`,
    folate_ug = `Fol (µg)`,
    niacin_mg = `NIA (mg)`,
    riboflavin_mg = `Ribf (mg)`,
    thiamin_mg = `Thia (mg)`,
    vitamin_b6_mg = `B6 (mg)`,
    vitamin_b12_ug = `B12 (µg)`,
    vitamin_d_ug = `D (µg)`,
    vitamin_e_mg = `E (mg)`,
    vitamin_a_ug_re = `A-er (µg_RE)`,
    vitamin_k_ug = `Vit_K (µg)`,
    vitamin_c_mg = `C (mg)`,
    magnesium_mg = `Mg (mg)`,
    phosphorus_mg = `P (mg)`,
    iron_mg = `Fe (mg)`,
    fd_ug = `Fd (µg)`,
    iodine_ug = `Id (µg)`,
    copper_mg = `Cu (mg)`,
    zinc_mg = `Zn (mg)`
  )
  
# Match with lookup table
nutrition_clean <- nutrition_main |>
  left_join(
    lookup_clean,
    by = c("Subject", "Date"),
    relationship = "many-to-one"
  ) |>
  select(
    ID, StudyDay, Day, Group,
    prescribed_energy_kcal:zinc_mg,
    comments, adaptation
  ) |>
  arrange(ID, Day)

# Check 
nutrition_clean |>filter(is.na(ID))
nutrition_clean |> count(ID, StudyDay) |> filter(n > 1)
colSums(is.na(nutrition_clean))

# clean liquid balance data  ----
str(liquid_balance_C1)
liquid_balance_main <- bind_rows(
  liquid_balance_C1 |>
    select(
      Subject = Subjects,
      Date,
      total_liquid_intake_g = `Total Liquid Intake (g)`,
      urine_output_g = `Diuresis (g)`,
      comments = `Comments - Commentaires`
    ),
  liquid_balance_C2 |>
    select(
      Subject = `Volunteer ID`,
      Date,
      total_liquid_intake_g = `Liquid Intake - Liquide ingéré`,
      urine_output_g = `Urine Output - Diurèse (24h)`,
      comments = `Comments - Commentaires`
    )
) |>
  mutate(Date = as.Date(Date),
    liquid_balance_g = total_liquid_intake_g - urine_output_g)

# Match with lookup table
liquid_balance_clean <- liquid_balance_main |>
  left_join(
    lookup_clean,
    by = c("Subject", "Date"),
    relationship = "one-to-one"
  ) |>
  select(ID, StudyDay, Day, Group,total_liquid_intake_g,urine_output_g,liquid_balance_g,comments ) |>
  arrange(ID, Day)

# Exclude incomplete liquid intake records ----
ad_libitum_days <- c(6, 45, 71)
ogtt_days <- c(8, 21, 67, 84)
vlcd_day <- 44
incomplete_intake_days <- c(ad_libitum_days,ogtt_days,vlcd_day)

liquid_balance_clean <- liquid_balance_clean |>
  mutate(
    total_liquid_intake_g = if_else(
      Day %in% incomplete_intake_days,
      NA_real_,
      total_liquid_intake_g
    ),
    liquid_balance_g = total_liquid_intake_g - urine_output_g
  )

# Check excluded liquid intake records
liquid_balance_clean |>
  filter(Day %in% incomplete_intake_days) |>
  group_by(Day, StudyDay) |>
  summarise(
    n = n(),
    intake_na = sum(is.na(total_liquid_intake_g)),
    balance_na = sum(is.na(liquid_balance_g)),
    urine_valid = sum(is.finite(urine_output_g)),
    .groups = "drop"
  )

# Individual deviations ----
liquid_balance_clean <- liquid_balance_clean |>
  mutate(
    urine_loss = (ID == "BRACE_Q" & Day == 1) | (ID == "BRACE_C" & Day == 32) | (ID == "BRACE_O" & Day == 1),
    urine_output_g = if_else(
      urine_loss,
      NA_real_,
      urine_output_g
    ),
    liquid_balance_g = total_liquid_intake_g - urine_output_g
  )

# Flag vomiting and illness-related leftovers recorded in the liquid balance

# comments and nutrition adaptation notes. Keep the measurements for analysis.
liquid_balance_clean <- liquid_balance_clean |>
  mutate(
    illness_event = case_when(
      ID == "BRACE_C" & Day == 27 ~ "sickness",          # HDT13
      ID == "BRACE_M" & Day == 104 ~ "vomiting",         # R+29
      ID == "BRACE_U" & Day == 62 ~ "vomiting",          # HDT48
      ID == "BRACE_U" & Day %in% c(63, 64) ~ "sickness", # HDT49-50
      ID == "BRACE_Y" & Day == 21 ~ "sickness",          # HDT7
      TRUE ~ NA_character_
    )
  )

# Define special diet days ----
ad_libitum_days <- c(6, 45, 71)
ogtt_days <- c(8, 21, 67, 84)
metaflex_days <- c(14, 24, 74)
vlcd_day <- 44

# Identify special diet events
diet_event <- function(day) {
  case_when(
    day %in% ad_libitum_days ~ "ad_libitum",
    day %in% ogtt_days ~ "OGTT",
    day %in% metaflex_days ~ "METAFLEX",
    day == vlcd_day ~ "VLCD",
    TRUE ~ NA_character_
  )
}

nutrition_clean <- nutrition_clean |> mutate(special_diet = diet_event(Day))
liquid_balance_clean <- liquid_balance_clean |> mutate(special_diet = diet_event(Day))

# Save cleaned nutrition and liquid balance datasets as CSV and RDS files.
write_csv(nutrition_clean,file.path(intake_output_dir, "nutrition_clean.csv"))
saveRDS(nutrition_clean,file.path(intake_output_dir, "nutrition_clean.RDS"))

write_csv(liquid_balance_clean, file.path(intake_output_dir, "liquid_balance_clean.csv"))
saveRDS(liquid_balance_clean,file.path(intake_output_dir, "liquid_balance_clean.RDS"))
