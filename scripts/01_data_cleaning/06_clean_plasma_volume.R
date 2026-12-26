# Plasma volume data cleaning
# X. Peng
#
# This script processes blood volume and plasma volume
# BDC and HDBR values represent the mean of two determinations. BDC−5、BDC−4;	HDT55、HDT59

# Libraries ----
library(tidyverse)
library(readxl)
# Open data ----
lookup_clean <- readRDS( "data/processed_data/lookup/lookup_table.RDS" )
pv_file <- file.path( "data/Original_data/02 - PLASMA VOLUME", "EXPERT GROUP PROCESSED DATA", "BRACE_BSM_PV_ALL_EXPERT-GROUP-PROCESSED-DATA.xlsx" )
pv_raw <- read_excel(
  pv_file,
  sheet = "Blad2",
  range = "A4:K30",
  col_names = c( "Subject", "BDC_hb_mass_g", "BDC_hb_g_dl", "BDC_bv_ml", "BDC_hct_pct", "BDC_pv_ml", "HDBR_hb_mass_g", "HDBR_hb_g_dl", "HDBR_bv_ml", "HDBR_hct_pct", "HDBR_pv_ml" ),
  col_types = "text")

str(pv_raw)
# Output directory ----
pv_output_dir <- "data/processed_data/06_plasma_volume"
dir.create( pv_output_dir, recursive = TRUE, showWarnings = FALSE )
# Clean plasma volume data ----
# Extract group labels and convert measurements to numeric
pv_long <- pv_raw |>
  mutate(
    source_group = if_else(
      is.na(Subject),
      BDC_hb_mass_g,
      NA_character_
    )
  ) |>
  fill(source_group) |>
  filter(!is.na(Subject)) |>
  mutate(
    across(
      starts_with(c("BDC_", "HDBR_")),
      as.numeric
    )
  )

# Reshape data from wide to long format
pv_long <- pv_long |>
  pivot_longer(
    cols = starts_with(c("BDC_", "HDBR_")),
    names_to = c("Phase", ".value"),
    names_pattern = "^(BDC|HDBR)_(.+)$"
  )

str(pv_long)

pv_long |> head()
# Match with lookup table ----
subject_lookup <- lookup_clean |>distinct(Subject, ID, Group)

pv_matched <- pv_long |>
  mutate(
    source_group = recode(
      source_group,
      "Exercise+ AG" = "Exercise_Gravity"
    )
  ) |>
  left_join(
    subject_lookup,
    by = "Subject",
    relationship = "many-to-one"
  )

# Check data ----
# Check group consistency
pv_matched |> count(source_group, Group)
# Check missing values
colSums(is.na(pv_matched))
# Check duplicate measurements
pv_matched |> count(ID, Phase) |> filter(n > 1)

pv_clean <- pv_matched |>
  select(
    ID, Group, Phase, hb_mass_g, hb_g_dl, bv_ml, hct_pct, pv_ml) |>
  arrange(ID, Phase)

pv_clean |>
  count(Group, Phase)

summary(pv_clean)
# Save results ----
saveRDS( pv_clean, file.path(pv_output_dir, "plasma_volume_clean.RDS") )
write_csv( pv_clean, file.path(pv_output_dir, "plasma_volume_clean.csv") )
