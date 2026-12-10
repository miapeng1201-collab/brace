# Baseline characteristics table
# X. Peng
#
# This script creates a baseline characteristics table by study group.


# Libraries

library(tidyverse)
library(tableone)

#open data

anthropometry_clean <- readRDS(
  "data/processed_data/06_anthropometry/anthropometry_clean.RDS"
)

#output direciton
table_output_dir <- "results/02_descriptive_analysis/tables"

dir.create(
  table_output_dir,
  recursive = TRUE,
  showWarnings = FALSE
)

#make a table
anthropometry_clean |>
  count(ID) |>
  filter(n > 1)



table1_variables <- c(
  "age_years",
  "height_cm",
  "weight_kg"
)

table1 <- CreateTableOne(
  vars = table1_variables,
  strata = "Group",
  data = anthropometry_clean,
  test = FALSE
)

print(
  table1,
  showAllLevels = TRUE,
  quote = FALSE,
  noSpaces = TRUE
)


#save

table1_output <- print(
  table1,
  showAllLevels = TRUE,
  quote = FALSE,
  noSpaces = TRUE,
  printToggle = FALSE
) |>
  as.data.frame() |>
  rownames_to_column("characteristic")

write_csv(
  table1_output,
  file.path(table_output_dir, "table1_baseline_characteristics.csv")
)
saveRDS(
  table1_output,
  file.path(
    table_output_dir,
    "table1_baseline_characteristics.RDS"
  )
)
