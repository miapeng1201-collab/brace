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

# Libraries
library(tidyverse)
library(readxl)

# Functions
normalize_stage_key <- function(stage) {
  stage |> 
    str_replace_all("[-+]", "") |> 
    str_replace_all("\\s+", "") |> 
    str_to_upper()
}

make_study_day <- function(stage_key) {
  case_when(
    str_detect(stage_key, "BDC") ~ str_replace(stage_key, "BDC", "Baseline_min"),
    str_detect(stage_key, "HDT") ~ str_replace(stage_key, "HDT", "Intervention_"),
    str_detect(stage_key, "R") ~ str_replace(stage_key, "R", "Recovery_")
  )
}

#### Output directories ####
processed_dir <- "data/processed_data/01body_weight"
daily_output_dir <- file.path(processed_dir, "daily_body_weight")
dexa_output_dir <- file.path(processed_dir, "dexa_body_composition")
mri_output_dir <- file.path(processed_dir, "mri_muscle")
anthropometry_output_dir <- file.path(processed_dir, "anthropometry")
lookup_output_dir <- "data/processed_data/lookup"

dir.create(daily_output_dir, recursive = TRUE, showWarnings = FALSE)
dir.create(dexa_output_dir, recursive = TRUE, showWarnings = FALSE)
dir.create(mri_output_dir, recursive = TRUE, showWarnings = FALSE)
dir.create(anthropometry_output_dir, recursive = TRUE, showWarnings = FALSE)

## Open data ##
lookup <- read_excel("data/processed_data/lookup/BRACE_subject_group_stage_day_lookup.xlsx")
daily_c1 <- read_excel("data/Original_data/01 - GENERAL DATA/03 - BODY WEIGHT/BRACE_GEN_BODY-WEIGHT_ALLC1.xlsx")
daily_c2 <- read_excel("data/Original_data/01 - GENERAL DATA/03 - BODY WEIGHT/BRACE_GEN_BODY-WEIGHT_ALLC2.xlsx")
dexa <- read_excel("data/Original_data/05 - METABOLISM/01 - RMR & DEXA BODY COMPOSITION/RAW DATA/BRACE_BSM_DEXA_BODYCOMP_ALL.xlsx")
mri <- read_excel("data/Original_data/05 - METABOLISM/02 - MRI MUSCLE/RAW DATA/BRACE_BSM_MRI_MUSCLE_ALL.xlsx")
anthropometry <- read_excel("data/Original_data/01 - GENERAL DATA/01 - ANTHROMORPHOMETRY/BRACE_GEN_SUB-CHARACTERITICS_ALLC1.xlsx")

#### Lookup table with subject IDs ####
str(lookup)

lookup_clean <- lookup |> 
    mutate(
      ID = str_c("BRACE_", Subject), .after = Subject,
      Group = as.factor(Group),
      Stage = as.factor(Stage),
      Subject = as.factor(Subject),
      StudyDay = make_study_day(stage_key),
      StudyDay = as.factor(StudyDay),
      Date = as.Date(Date),
      DateTime = as.POSIXct(DateTime),
      Group= case_when(
        Group == "ExAG" ~ "Exercise_Gravity",
        Group == "Ex" ~ "Exercise",
        TRUE ~ Group
      )
    )

str(lookup_clean)

#### Daily body weight ####
str(daily_c1)

daily_c1_clean <- daily_c1 |>
  mutate(
    cohort = "C1",
    ID = as.factor(str_c("BRACE_",Record)),
    Stage = str_extract(`Event Name`, "^[^ ]+"),
    stage_key = normalize_stage_key(Stage),
    StudyDay = make_study_day(stage_key),
    StudyDay = as.factor(StudyDay),
    DateTime = as.POSIXct(`Date - Heure - Première prise de constantes`),
    Date = as.Date(DateTime),
    daily_body_weight_kg = as.numeric(`Poids - Weight (Kg):`),
    measurement = "weighing scale",
    )|> 
  select(
    cohort, ID, StudyDay,daily_body_weight_kg,Subject = Record,stage_key,
    Date, DateTime, measurement)

head(daily_c1_clean)
str(daily_c1_clean)

str(daily_c2)
tail(daily_c2[which(daily_c2$`Volunteer ID` == "Z" & daily_c2$`Study day - Jour d'étude` == "HDT37"),])

daily_c2_clean <- daily_c2 |> 
  mutate(
    cohort = "C2",
    Subject = as.factor(`Volunteer ID`),
    ID = as.factor(str_c("BRACE_",Subject)),
    stage_key = normalize_stage_key(`Study day - Jour d'étude`),
    StudyDay = make_study_day(stage_key),
    DateTime = as.POSIXct(`Date et heure - Date and Time`),
    Date = as.Date(DateTime),
    daily_body_weight_kg = as.numeric(`Poids - Weight (Kg)`), # two missings ND Z HDT37; Y HDT37
    measurement = "weighing scale"
  ) |> 
  select(
    cohort, ID, StudyDay, daily_body_weight_kg, Subject, stage_key,
    Date, DateTime, measurement)

head(daily_c2_clean)
names(daily_c2_clean)
names(daily_c1_clean)
str(daily_c1_clean)
str(daily_c2)

daily_bw_merged <- bind_rows(daily_c1_clean, daily_c2_clean)
names(daily_bw_merged)

daily_bw_merged2 <- daily_bw_merged |> 
left_join(
    lookup_clean |> 
      select(ID, stage_key, Group),
    by = c("ID","stage_key")
  )

names(daily_bw_merged2)
head(daily_bw_merged2)
dim(daily_bw_merged2)
dim(daily_bw_merged2)
str(daily_bw_merged2)

#### DEXA body composition ####
colnames(dexa) <- colnames(dexa) |> str_to_lower() |> str_replace_all( " ", "_")

dim(dexa)

dexa_merged <- dexa |> 
  mutate(
    ID = str_c("BRACE_", last_name),
    cohort = str_remove_all(first_name, "BRACE "),
    stage_key = normalize_stage_key(study_day),
  ) |> 
  select(-last_name, -first_name, -birthdate, -sex, -pfile_name) |> 
  left_join(lookup_clean)
head(dexa_merged)
names(dexa_merged)
dim(dexa_merged)

#### MRI thigh muscle ####
colnames(mri) <- colnames(mri) |> str_replace_all("%", "percent") |> str_replace_all(" ", "_")
colnames(mri)
str(mri)

mri_clean <- mri |> 
  transmute(ID = str_c("BRACE_", subject_long ),
          Group= case_when(
            group_long == "AGB" ~ "Exercise_Gravity",
            group_long == "B" ~ "Exercise",
            group_long == "CTRL" ~ "Control",
            TRUE ~ group_long
          ),
         StudyDay= recode(
     timepoint_long,
      "POST" = "Intervention_52",
      "PRE"  = "Baseline_min9"
    ),
          total_thigh_fat_free_muscle_volume_l = tot_volume,
          total_thigh_muscle_fat_infiltration_percent = tot_percent
) 
names(mri_clean)
str(mri_clean)

# Antropometry
# The C1 Excel file already contains C2 data.
names(anthropometry)
anthropometry_clean <- anthropometry |>
  transmute(
    ID = as.factor(str_c("BRACE_", Subjects)),
    StudyDay = "Baseline_min14",
    age_years = `Age\n(yrs)`,
    height_cm = `Height (cm)`,
    weight_kg = `Weight (kg)`
  )|>
  left_join(
    lookup_clean |>
      distinct(ID, Group),
    by = "ID"
  )
str(anthropometry_clean)

#Save
write.csv(lookup_clean, file.path(lookup_output_dir, "lookup_table.csv"))
saveRDS(lookup_clean, file.path(lookup_output_dir, "lookup_table.RDS"))

write_csv(daily_bw_merged2, file.path(daily_output_dir, "daily_body_weight_clean.csv"))
saveRDS(daily_bw_merged2, file.path(daily_output_dir,"daily_body_weight_clean.RDS"))

write_csv(dexa_merged, file.path(dexa_output_dir, "dexa_clean.csv"))
saveRDS(dexa_merged, file.path(dexa_output_dir, "dexa_clean.RDS"))

write_csv(mri_clean, file.path(mri_output_dir, "body_weight_mri_clean.csv"))
saveRDS(mri_clean, file.path(mri_output_dir, "body_weight_mri_clean.RDS"))

write_csv(anthropometry_clean, file.path(anthropometry_output_dir,"anthropometry_clean.csv"))
saveRDS(anthropometry_clean, file.path(anthropometry_output_dir, "anthropometry_clean.RDS"))

