# Finapres candidate-window processing
# X. Peng
# Purpose:
# Prepare candidate summaries and review lists before manual window selection.
# Results from this script are provisional, not final analysis data.
#
# Workflow:
# Read ten variables from C1 and C2; exclude N_Merger_AHD files.
# Define each file's default window from 200 to 20 s before its maximum time.
# Check numeric BraCal results and identify empty or uncalibrated windows.
# Calculate valid/missing counts, mean, median, SD, IQR, and CV (%).
# Select review visits using calibration/data flags, HR/BP mean-median gaps,
# and the ten highest finite CV values per variable.
# Select reference visits using the three lowest calibrated CV values per variable.
# Export all variables from selected visits for plotting in descriptive script 05.
# Retain N BDC-6 in the review inputs; apply no manual windows or final exclusions.
# Manual decisions and final analysis exports will follow visual review.

# Libraries ----
library(tidyverse)

# Output directories ----
finapress_output_dir <- "data/processed_data/03_finapress"
dir.create(finapress_output_dir, recursive = TRUE, showWarnings = FALSE)

# Open data ----
lookup_clean <- readRDS("data/processed_data/lookup/lookup_table.RDS")
c1_extract_dir <- "data/Original_data/03 - FINAPRESS/C1/RawData/CSV EXTRACTED"

# Find the ten selected variables 
finapres_raw_files <- list.files(
  path = c(
    c1_extract_dir,
    "data/Original_data/03 - FINAPRESS/C2/RawData"
  ),
  pattern = " (HR|reSYS|reDIA|SV|CO|SVI|CI|SVR|SVRI|BRS)\\.csv$",
  recursive = TRUE,
  full.names = TRUE,
  ignore.case = TRUE
) |>
  str_subset("/N_Merger_AHD/", negate = TRUE)
length(finapres_raw_files) # 3600 files

finapres_file_index <- tibble(file= finapres_raw_files ) |> mutate(
    Subject = str_match(
      file,
      "BRACE_SALT_FINAPRES_RAW_CSV_([^_]+)_"
    )[, 2],
    Stage_original = str_match(
      file,
      "BRACE_SALT_FINAPRES_RAW_CSV_[^_]+_([^_]+)_"
    )[, 2],
    Stage = recode(
      Stage_original,
      "BDC-10" = "BDC-12",
      "BDC-11" = "BDC-12",
      "HDT50" = "HDT49",
      "HDT56" = "HDT55"
    ),
    stage_key = str_remove_all(Stage, "[-+]")
  ) |> left_join(
    lookup_clean,
    by = c("Subject", "stage_key"),
    relationship = "many-to-one",
    suffix = c("", "_lookup")
  )
head(finapres_file_index)
names(finapres_file_index)

# Read raw Finapres files ----
finapres_raw_data <- vector("list", nrow(finapres_file_index))

for (i in seq_len(nrow(finapres_file_index))) {
  data <- read.csv2(
    file = finapres_file_index$file[i],
    skip = 7,
    dec = ".",
    na.strings = "",
    strip.white = TRUE,
    check.names = FALSE
  )

  finapres_raw_data[[i]] <- data[
    , !is.na(names(data)) & names(data) != "",
    drop = FALSE
  ]
}

# Check BraCal results ----
finapres_window_checks <- finapres_file_index
finapres_window_checks$n_bracal <- NA_integer_
finapres_window_checks$bracal_time <- NA_real_

for (i in seq_along(finapres_raw_data)) {
  data <- finapres_raw_data[[i]]

  result_rows <- grepl("BraCal:\\s*[0-9]", data[["Marker"]])
  finapres_window_checks$n_bracal[i] <- sum(result_rows)

  if (any(result_rows)) {
    finapres_window_checks$bracal_time[i] <-
      max(data[["Time(sec)"]][result_rows])
  }
}

# Define default analysis windows ----
finapres_window_checks$t_end <- NA_real_

for (i in seq_along(finapres_raw_data)) {
  data <- finapres_raw_data[[i]]

  finapres_window_checks$t_end[i] <-
   max(data[["Time(sec)"]], na.rm = TRUE)
}

finapres_window_checks <- finapres_window_checks |>
  mutate(
    start_s = t_end - 200,
    stop_s = t_end - 20
  )

# Check default analysis windows ----
finapres_window_checks$n_window_rows <- NA_integer_
finapres_window_checks$window_after_bracal <- NA

for (i in seq_along(finapres_raw_data)) {
  data <- finapres_raw_data[[i]]
  record <- finapres_window_checks[i, ]

  window <- data |>
    filter(between(.data[["Time(sec)"]], record$start_s, record$stop_s))

  finapres_window_checks$n_window_rows[i] <- nrow(window)

  if (nrow(window) > 0 && !is.na(record$bracal_time)) {
    finapres_window_checks$window_after_bracal[i] <-
      all(window[["Time(sec)"]] > record$bracal_time)
  }
}

# Classify default-window checks ----
finapres_window_checks <- finapres_window_checks |>
  mutate(
    bracal_status = case_when(
      n_window_rows == 0 ~ "empty_window",
      n_bracal == 0 ~ "no_bracal",
      window_after_bracal ~ "after_bracal",
      TRUE ~ "window_review"
    )
  )

finapres_window_checks |>
  count(bracal_status)

finapres_window_checks |>
  filter(bracal_status != "after_bracal") |>
  count(Subject, Stage, bracal_status) |>
  arrange(Subject, Stage) |>
  print(n = Inf)

# Identify measurement variables ----
finapres_window_checks$Measurement <- NA_character_

for (i in seq_along(finapres_raw_data)) {
  finapres_window_checks$Measurement[i] <-
    names(finapres_raw_data[[i]])[2] |>
    str_replace_all("[^A-Za-z0-9]+", "_") |>
    str_remove("_$")
}

# Calculate statistics for a specified time window
summarise_finapres_window <- function(data, start_s, stop_s) {
  window <- data |>
    filter(between(.data[["Time(sec)"]], start_s, stop_s))

  values <- window[[2]]
  n_valid <- sum(!is.na(values))

  tibble(
    n_window_rows = nrow(window),
    n_valid = n_valid,
    n_missing = sum(is.na(values)),
    Mean = if (n_valid > 0) mean(values, na.rm = TRUE) else NA_real_,
    Median = if (n_valid > 0) median(values, na.rm = TRUE) else NA_real_,
    SD = if (n_valid > 1) sd(values, na.rm = TRUE) else NA_real_,
    IQR = if (n_valid > 0) IQR(values, na.rm = TRUE) else NA_real_,
    CV_percent = if (n_valid > 1 && Mean > 0) {
      100 * SD / Mean
    } else NA_real_
  )
}

# Calculate statistics for all candidate windows
window_statistics <- vector("list", length(finapres_raw_data))

for (i in seq_along(finapres_raw_data)) {
  window_statistics[[i]] <- summarise_finapres_window(
    data = finapres_raw_data[[i]],
    start_s = finapres_window_checks$start_s[i],
    stop_s = finapres_window_checks$stop_s[i]
  )
}

finapres_time_results <- bind_cols(
  finapres_window_checks |> select(-n_window_rows),
  bind_rows(window_statistics)
)


# Flag candidate windows for manual review ----
finapres_time_results <- finapres_time_results |>
  mutate(
    mean_median_gap = abs(Mean - Median),
    review_bracal = bracal_status != "after_bracal",
    review_no_data = n_valid == 0,
    review_mean_median =
      Measurement %in% c("HR_bpm", "reSYS_mmHg", "reDIA_mmHg") &
      !is.na(mean_median_gap) &
      mean_median_gap > 3,
    needs_review =
      review_bracal | review_no_data | review_mean_median
  )

cv_review_candidates <- finapres_time_results |>
  filter(is.finite(CV_percent)) |>
  group_by(Measurement) |>
  slice_max(CV_percent, n = 10, with_ties = FALSE) |>
  ungroup() 

cv_review_candidates|>
  select(
    Subject, Stage, Measurement, Mean, Median,
    SD, IQR, CV_percent, n_valid,n_missing, bracal_status, mean_median_gap
  ) |>
  print(n = 100)

review_visits <- bind_rows(
  cv_review_candidates |>
    select(Subject, Stage),

  finapres_time_results |>
    filter(
      bracal_status != "after_bracal" |
      n_valid == 0 |
      review_mean_median
    ) |>
    select(Subject, Stage)
) |>
  distinct(Subject, Stage) |>
  arrange(Subject, Stage)

print(review_visits, n = Inf)
review_records <- finapres_time_results |>
  semi_join(review_visits, by = c("Subject", "Stage"))

review_records |>
  count(Subject, Stage, name = "n_variables") |>
  print(n = Inf)

#selecl after after_bracal and low cv as reference
cv_reference_records <- finapres_time_results |>
  filter(
    is.finite(CV_percent),n_valid > 1,bracal_status == "after_bracal"
  ) |>
  group_by(Measurement) |>
  slice_min(CV_percent, n = 3, with_ties = FALSE) |>
  ungroup()

# Expand low-CV reference selections to complete visits
reference_visits <- cv_reference_records |>
  distinct(Subject, Stage)

reference_records <- finapres_time_results |>
  semi_join(reference_visits, by = c("Subject", "Stage"))

finapres_plot_records <- bind_rows(
  review_records |>
    mutate(plot_group = "Review"),
  reference_records |>
    mutate(plot_group = "Reference")
)



# Apply decisions after visual review ----
finapres_final_results <- finapres_time_results |>
  mutate(
    start_s = case_when(
      Subject == "A" & Stage == "HDT19" ~ 330,
      Subject == "M" & Stage == "HDT7" ~ 510,
      Subject == "N" & stage_key == "BDC6" ~ NA_real_,
      TRUE ~ start_s
    ),
    stop_s = case_when(
      Subject == "A" & Stage == "HDT19" ~ 390,
      Subject == "M" & Stage == "HDT7" ~ 540,
      Subject == "N" & stage_key == "BDC6" ~ NA_real_,
      TRUE ~ stop_s
    )
  )

# Recalculate the three visits after manual review
for (i in which(
  (finapres_final_results$Subject == "A" &
     finapres_final_results$Stage == "HDT19") |
  (finapres_final_results$Subject == "M" &
     finapres_final_results$Stage == "HDT7") |
  (finapres_final_results$Subject == "N" &
     finapres_final_results$stage_key == "BDC6")
)) {
  statistics <- summarise_finapres_window(
    data = finapres_raw_data[[i]],
    start_s = finapres_final_results$start_s[i],
    stop_s = finapres_final_results$stop_s[i]
  )

  finapres_final_results[i, names(statistics)] <- statistics
}

dim(finapres_final_results)

# Save candidate summaries and review inputs ----
saveRDS(finapres_time_results,file.path(finapress_output_dir, "finapres_time_results.RDS"))
write_csv(finapres_time_results,file.path(finapress_output_dir, "finapres_time_results.csv"))
saveRDS(finapres_final_results,file.path(finapress_output_dir, "finapres_final_results.RDS"))
write_csv(finapres_final_results,file.path(finapress_output_dir, "finapres_final_results.csv"))

write_csv(finapres_plot_records,file.path(finapress_output_dir, "finapres_plot_records.csv"))
