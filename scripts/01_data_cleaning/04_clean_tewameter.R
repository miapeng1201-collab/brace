# Tewameter data cleaning
# X. Peng
# This script processes raw Tewameter Excel files from C1 and C2.
#
# Workflow:
# 1. Find raw C1 and C2 files, excluding test and Overview files.
# 2. Calculate measurement-level statistics within 35–55 s.
#（ For U at BDC-6, instrument-reported TEWL values were used because raw time-series data were unavailable. ）
# 3. Exclude measurements with fewer than 13 valid records or CV >7.5%.
# 4. Match lookup information using subject and measurement date.
# 5. Calculate each eligible measurement's deviation from the daily median.
# 6. For days with at least three eligible measurements, exclude deviations
#    >20% from the original daily median in a single pass.
# 7. Calculate daily means and medians using retained measurements.
# 8. Calculate daily ambient and skin temperature and relative humidity.
# 9. Standardize study-day labels.
# 10. Flag daily mean TEWL values differing by more than 50% from
#     both adjacent valid measurements or exceeding 20 g/m²/h.
# 11. Retain flagged values for manual review.
# 12. Save measurement-level QC and daily TEWL results.
# The daily median is used as a robust reference for identifying outliers among repeated measurements.
# The arithmetic mean of retained measurements is used as the final daily TEWL value for subsequent analyses.

# Libraries
library(tidyverse)
library(readxl)

# Output directories
tewameter_output_dir <- "data/processed_data/04_tewameter"
dir.create(tewameter_output_dir,recursive = TRUE,showWarnings = FALSE)

# open data 
tewameter_files <- list.files(
  path = c("data/Original_data/04 - TEWAMETER/C1/Tewameter","data/Original_data/04 - TEWAMETER/C2/Tewameter"),
  pattern = "\\.xlsx$",
    recursive = TRUE,full.names = TRUE)|>
  str_subset("/test001/|Overview", negate = TRUE) |>
  setdiff(c(
    "data/Original_data/04 - TEWAMETER/C1/Tewameter/A/2023_04_09_17_06_58_[02].xlsx",
    "data/Original_data/04 - TEWAMETER/C1/Tewameter/B/2023_04_09_19_10_23_[02].xlsx"
  ))
u_file <- "data/Original_data/04 - TEWAMETER/C2/Tewameter/U/1/Overview_2024_07_16_13_26_22.xlsx"
lookup_clean <- readRDS("data/processed_data/lookup/lookup_table.RDS")

# Extract mean TEWL values within 35–55 s
length(tewameter_files)
tewl_results <- list()
result_index <- 1

for (file in tewameter_files) {
  raw_data <- read_excel(file, sheet = "Raw Data")
  ambient_data <- read_excel(file, sheet = "Measurements") |>
  transmute(
    measurement_number = as.integer(`Order of Measurement`),
    ambient_temperature_c =
      as.numeric(`Ambient Temperature Measurement [C°]`),
    ambient_relative_humidity_pct =
      as.numeric(`Ambient Relative Humidity Measurement [%]`),
    skin_temperature_c =
        as.numeric(`Temperature Skin Last [C°]`),
    skin_relative_humidity_pct =
        as.numeric(`RH Skin Robust [%]`))

  measurement_starts <- which(
    str_detect(names(raw_data), "^Measurement_")
  )

  measurement_ends <- c(
    measurement_starts[-1] - 1,
    ncol(raw_data)
  )

  for (i in seq_along(measurement_starts)) {
    print(i)
    start <- measurement_starts[i]
    end <- measurement_ends[i]

    one_measurement <- raw_data[-1, start:end]
    names(one_measurement) <- as.character(raw_data[1, start:end])

    tewl_results[[result_index]] <- one_measurement |>
      transmute(
        elapsed_time_s = as.numeric(`Elapsed Time [s]`),
        tewl_g_m2_h = as.numeric(`TEWL [g/m²/h]`)
      ) |>
      filter(between(elapsed_time_s, 35, 55)) |>
            summarise(
        n_total = n(),
        n_valid = sum(!is.na(tewl_g_m2_h)),
        tewl_mean = if (n_valid > 0) {mean(tewl_g_m2_h, na.rm = TRUE)} else NA_real_,
        tewl_median = if (n_valid > 0) {median(tewl_g_m2_h, na.rm = TRUE)} else NA_real_,
        tewl_sd = if (n_valid >= 2) {sd(tewl_g_m2_h, na.rm = TRUE)} else NA_real_,
        tewl_iqr = if (n_valid > 0) {IQR(tewl_g_m2_h, na.rm = TRUE)} else NA_real_,
        cv_pct = if (!is.na(tewl_mean) && tewl_mean > 0) {100 * tewl_sd / tewl_mean} else NA_real_
      ) |>
      mutate(
  source_file = file,
  measurement_id = names(raw_data)[start],
  measurement_number = as.integer(
    str_extract(measurement_id, "\\d+$"))
) |>
left_join(
  ambient_data,
  by = "measurement_number",
  relationship = "many-to-one"
)    
    result_index <- result_index + 1
  }}

# Combine measurement results into one table
tewameter_qc <- bind_rows(tewl_results)
dim(tewameter_qc)
table(tewameter_qc$n_valid)

tewameter_qc <- tewameter_qc |>
  mutate(
    qc_status = case_when(
      n_valid == 0 ~ "no_valid_data",
      n_valid < 13 ~ "insufficient_valid_records",
      tewl_mean <= 0 ~ "non_positive_tewl",
      cv_pct > 7.5 ~ "excluded_cv_over7.5",# The 7.5% threshold was selected after inspecting the CV histogram in script 02_05
      TRUE ~ "eligible"
    )
  )
summary(tewameter_qc$cv_pct)

# Count measurements in each category
tewameter_qc |>
  count(qc_status) |>
  mutate(percentage = round(n / sum(n) * 100, 2))

# Identify measurements eligible for daily aggregation
tewameter_qc <- tewameter_qc |>
  mutate(
    retained = qc_status == "eligible" &
      is.finite(cv_pct) &
      is.finite(tewl_mean))

# Include instrument-reported TEWL for U at BDC-6(Raw time-series data are unavailable)
u_bdc6 <- read_excel(u_file, sheet = "TMHex") |>
  filter(is.finite(`TEWL Robust [g/m²/h]`)) |>
  transmute(
    Subject,
    measurement_date = as.Date(`Time & Date Session`),
    source_file = u_file,
    measurement_number = as.integer(`Order of Measurement`),
    measurement_id = paste0("Measurement_", measurement_number),
    tewl_mean = `TEWL Robust [g/m²/h]`,
    ambient_temperature_c = `Ambient Temperature Measurement [C°]`,
    ambient_relative_humidity_pct = `Ambient Relative Humidity Measurement [%]`,
    skin_temperature_c = `Temperature Skin Last [C°]`,
    skin_relative_humidity_pct = `RH Skin Robust [%]`,
    qc_status = "instrument_reported",
    retained = TRUE)

# Extract matching keys and add lookup information
tewameter_qc <- tewameter_qc |>
  mutate(
    Subject = str_match(source_file, "/Tewameter/([^/]+)/" )[, 2],
    measurement_date = as.Date(
      str_extract(basename(source_file), "\\d{4}_\\d{2}_\\d{2}"),
      format = "%Y_%m_%d")  ) |>
    bind_rows(u_bdc6) |>
  left_join(
    lookup_clean |>
      transmute(
        Subject = as.character(Subject),
        measurement_date = as.Date(Date),
        ID, Group, Stage, stage_key, StudyDay, Day
      ) |>
      distinct(),
    by = c("Subject", "measurement_date"),
    relationship = "many-to-one"
  )
head(tewameter_qc)

# Check unmatched measurements
tewameter_qc |>
  filter(is.na(ID)) |>
  distinct(Subject, measurement_date)

str(tewameter_qc)

# Calculate daily reference values from eligible measurements
tewl_daily_summary <- tewameter_qc |>
  group_by(Subject, measurement_date) |>
  summarise(
    n_total = n(),
    n_retained = sum(retained),
    daily_median = if (n_retained > 0) {median(tewl_mean[retained])} else NA_real_,
    .groups = "drop"
  )
# Calculate each eligible measurement's deviation from the daily median
tewameter_qc <- tewameter_qc |>
  left_join(
    tewl_daily_summary |>
      select(Subject, measurement_date, n_retained, daily_median),
    by = c("Subject", "measurement_date"),
    relationship = "many-to-one"
  ) |>
  mutate(
    absolute_relative_deviation = if_else(
      retained & is.finite(daily_median),
      abs(tewl_mean - daily_median) / abs(daily_median),
      NA_real_
    ),
    repeat_review_status = if_else(
      n_retained < 3,
      "too_few_repeats",
      "available_for_review"
    )
  )
ggpubr::gghistogram(tewameter_qc$daily_median)

tewameter_qc |>
  select(Subject, measurement_date, measurement_id,retained, tewl_mean, daily_median,absolute_relative_deviation, n_retained,) |>
  head()

# Exclude eligible measurements exceeding 20% deviation from the original daily median
tewameter_qc <- tewameter_qc |>
  mutate(
    excluded_between_repeats =
      retained & n_retained >= 3 & is.finite(absolute_relative_deviation) &
      absolute_relative_deviation > 0.20,
    qc_status = if_else(
      excluded_between_repeats,"excluded_deviation_over20",qc_status
    ),
    retained_final = retained & !excluded_between_repeats
  )

# Recalculate daily medians after between-repeat exclusions
tewl_daily_final <- tewameter_qc |>
  group_by(Subject, measurement_date,ID, Group, Stage, stage_key, StudyDay, Day) |>
  summarise(
    n_before = sum(retained),
    n_excluded = sum(excluded_between_repeats),
    n_retained = sum(retained_final),
    daily_median_before = first(daily_median),
    daily_median = if (n_retained > 0) {
      median(tewl_mean[retained_final])
    } else NA_real_,
    daily_mean = if (n_retained > 0) {
      mean(tewl_mean[retained_final])
    } else NA_real_,
    daily_diff_meanmedian = daily_median - daily_mean,
    ambient_temperature_c =mean(ambient_temperature_c[retained_final], na.rm = TRUE),
    ambient_relative_humidity_pct =mean(ambient_relative_humidity_pct[retained_final], na.rm = TRUE),
    skin_temperature_c =mean(skin_temperature_c[retained_final], na.rm = TRUE),
    skin_relative_humidity_pct =mean(skin_relative_humidity_pct[retained_final], na.rm = TRUE),
    .groups = "drop"
  )
ggpubr::gghistogram(tewl_daily_final$daily_diff_meanmedian)

# Check excluded and remaining measurement counts
sum(tewameter_qc$excluded_between_repeats)
ggpubr::gghistogram(tewl_daily_final$n_excluded)
table(tewl_daily_final$n_retained, useNA = "ifany")
ggpubr::gghistogram(tewl_daily_final$n_retained)

# Count daily median values available for each subject
tewl_daily_final |>
  group_by(Subject) |>
  summarise(
    n_days = n(),
    n_valid_medians = sum(!is.na(daily_median)),
    n_missing_medians = sum(is.na(daily_median)),
    .groups = "drop"
  ) |>
  print(n = Inf)

# Standardize analysis study-day labels
tewl_daily_matched <- tewl_daily_final |>
  mutate(
    StudyDay = recode(
      as.character(StudyDay),
      "Baseline_min10" = "Baseline_min12",
      "Baseline_min11" = "Baseline_min12",
      "Intervention_50" = "Intervention_49",
      "Intervention_56" = "Intervention_55"
    )
  )|>
  select(-Day) |>
  left_join(
    lookup_clean |>
      transmute(
        ID = as.character(ID),
        StudyDay = as.character(StudyDay),
        Day
      ) |>
      distinct(),
    by = c("ID", "StudyDay"),
    relationship = "many-to-one"
  ) |> 
  select(ID, Group, StudyDay, Day, daily_median,daily_mean,ambient_temperature_c,ambient_relative_humidity_pct,skin_temperature_c,skin_relative_humidity_pct)
  
any(is.na(tewl_daily_matched$StudyDay)) # FALSE

# Flag dates differing by more than 50% from both adjacent valid measurements
tewl_neighbor_review <- tewl_daily_matched |>
  filter(is.finite(daily_mean)) |>
  arrange(ID, Day) |>
  group_by(ID) |>
  mutate(
    previous_value = lag(daily_mean),
    next_value = lead(daily_mean),
    previous_change = if_else(
      previous_value > 0,
      abs(daily_mean - previous_value) / previous_value,
      NA_real_
    ),
    next_change = if_else(
      next_value > 0,
      abs(daily_mean - next_value) / next_value,
      NA_real_
    ),
    review_over50 = coalesce(
      previous_change > 0.50 & next_change > 0.50,
      FALSE
    )
  ) |>
  ungroup()

# Inspect dates flagged for review
tewl_neighbor_review |>
  filter(review_over50) |>
  select(
    ID, StudyDay, Day,previous_value, daily_mean, next_value,previous_change, next_change
  ) |>
  print(n = Inf)

# Flag daily TEWL values for manual review ----
tewl_clean <- tewl_daily_matched |>
  left_join(
    tewl_neighbor_review |>
      select(ID, Day, review_over50),
    by = c("ID", "Day"),
    relationship = "one-to-one"
  ) |>
  mutate(
    review_over20 = daily_mean> 20)

# Exclude L at BDC-6 due to cream application  Source: C1 protocol deviations, row 71
tewl_clean <- tewl_clean |>
  mutate(
    across(
      c(daily_mean, daily_median),
      ~ if_else(
        ID == "BRACE_L" & StudyDay == "Baseline_min6",
        NA_real_, .x ) ) )

# Save
saveRDS(tewameter_qc, file.path(tewameter_output_dir, "tewameter_qc.RDS"))
write_csv(tewameter_qc, file.path(tewameter_output_dir, "tewameter_qc.csv"))
saveRDS(tewl_clean,file.path(tewameter_output_dir, "tewl_clean.RDS"))
write_csv(tewl_clean,file.path(tewameter_output_dir, "tewl_clean.csv"))
