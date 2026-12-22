
# Urine data cleaning
# X. Peng
#
# This script processes daily urine collection data.
# from C1 and C2 using re-measured urine results.
#
# Workflow:
# 1. Read the first table from the original Excel file.
# 2. Standardize variable names and data types.
# 3. Correct two records for subject O from HDT42 to HDT43.
# 4. Match urine records with the study lookup table.
# 5. Check missing urine volumes and collection periods.
# 6. Calculate 24-hour urine volume and volume-weighted concentrations from complete fractionated collections.
# 7. Combine original and calculated 24-hour urine records.

# Libraries
library(tidyverse)
library(readxl)

# Output directories
urine_output_dir <- "data/processed_data/05_urine"
dir.create(urine_output_dir,recursive = TRUE,showWarnings = FALSE)

# open data 
urine_raw <- read_excel("data/Original_data/01 - GENERAL DATA/06 - URINE/Urine_Remeasured.xlsx",skip = 1,col_types = "text") |>select(1:20)
lookup_clean <- readRDS("data/processed_data/lookup/lookup_table.RDS")
# clean urine data
str(urine_raw)

# Clean urine data ----
urine_main <- urine_raw |>
  filter(!is.na(Subject), !is.na(Period)) |>select(
    Subject,Day = Day2,period = Period,comments = Comment...10,
    urine_volume = Volume,
    `Urea (mg/dl)`:`Chloride (mmol/L)`
  ) |>
  rename_with( ~ .x |>
      str_to_lower() |>
      str_replace("^creatinin ", "creatinine ") |>
      str_replace_all("[^a-z0-9]+", "_") |>
      str_remove("_$"),
    `Urea (mg/dl)`:`Chloride (mmol/L)`
  ) |>mutate(
    Day = as.numeric(Day),
    urine_volume = as.numeric(na_if(urine_volume, "na")),
    across(urea_mg_dl:chloride_mmol_l, as.numeric) )

# Correct collection date for subject O ----
# Two records labelled HDT42 belong to HDT43.
urine_main <- urine_main |>
  mutate(
    Day = if_else(
        Subject == "O" & Day == 56 &((period == "mo" & urine_volume == 196) | (period == "dt" & urine_volume == 882)),
      57,
      Day,
      missing = Day))

# Match with lookup table ----
urine_merged <- urine_main |>
  left_join(lookup_clean,
    by = c("Subject", "Day"),
    relationship = "many-to-one")
str(urine_merged)
dim(urine_merged)

# Check unmatched records ----
urine_merged |>
  filter(is.na(ID)) |>
  select(Subject, Day, period)

# Check fractionated urine collections ----
urine_periods <- urine_merged |>
  filter(period %in% c("mo", "dt", "ev")) |>
  group_by(ID, StudyDay, Day, Group)

urine_qc <- urine_periods |>
  summarise(
    n_records = n(),
    n_periods = n_distinct(period),
    n_missing_volume = sum(is.na(urine_volume)),
    complete = n_records == 3 &
      n_periods == 3 &
      all(is.finite(urine_volume) & urine_volume > 0),
    .groups = "drop"
  )
# Check incomplete urine collections
urine_qc |>filter(!complete)
table(urine_qc$complete)
urine_merged |>
  filter(is.na(urine_volume)) |>
  select(ID, StudyDay, Day, period, urine_volume, comments) |>
  print(n = Inf)

# Calculate 24-hour urine results ----
# Sum urine volumes across the three collection periods.
# Calculate volume-weighted concentrations for each analyte.
urine_24h <- urine_periods |>
  semi_join(
    urine_qc |>
      filter(complete),
    by = c("ID", "Day")
  ) |>
  summarise(
    across(
      urea_mg_dl:chloride_mmol_l,
      ~ weighted.mean(.x, urine_volume)
    ),
    urine_volume = sum(urine_volume),
    period = "24h",
    comments = "Calculated from mo, dt and ev.",
    .groups = "drop"
  )

str(urine_24h)
dim(urine_24h)
colSums(is.na(urine_24h))

# Check overlap with original 24-hour records ----
urine_merged |>
  filter(period == "24h") |>
  semi_join( urine_24h, by = c("ID", "StudyDay") )

# Combine original and calculated urine records ----
urine_clean <- bind_rows(
  urine_merged,
  urine_24h
) |>select(
    ID, StudyDay, Day, Group,period, urine_volume,comments,urea_mg_dl:chloride_mmol_l
  ) |> arrange(ID, Day)


# Check final dataset ----
urine_clean |>count(ID, StudyDay, period) |>filter(n > 1)

# Save 
write_csv(urine_clean,file.path(urine_output_dir, "urine_clean.csv"))
saveRDS(urine_clean,  file.path(urine_output_dir, "urine_clean.RDS"))

