# Measurement quality checks: Finapres and Tewameter
# X. Peng
# Purpose:
# Read saved measurement-level QC summaries and inspect original time series.
# Finapres: plot all variables for review and low-CV reference visits selected in 03b.
# Review selections are exploratory flags, not automatic exclusions.
# Tewameter: inspect the CV distribution and plot measurements with CV >7.5%.
# These plots do not change windows, exclusions, or processed results.
# Run from the BRACE project root after the corresponding cleaning scripts.

# Libraries ----
library(tidyverse)
library(readxl)

# Output directories ----
qc_output_dir <- "results/02_descriptive_analysis/measurement_quality_checks"
dir.create(qc_output_dir, recursive = TRUE, showWarnings = FALSE)

# Open data ----
plot_records <- read_csv( "data/processed_data/03_finapress/finapres_plot_records.csv")
finapres_qc <- readRDS("data/processed_data/03_finapress/finapres_time_results.RDS")
tewameter_qc <- readRDS("data/processed_data/04_tewameter/tewameter_qc.RDS")


# Finapres quality checks ----
#hisgram CV
finapres_qc |>
  filter(is.finite(CV_percent)) |>
  ggplot(aes(x = CV_percent)) +
  geom_histogram(bins = 30, fill = "steelblue", colour = "white") +
  facet_wrap(~ Measurement, scales = "free", ncol = 2) +
  labs(
    x = "Within-window CV (%)",
    y = "Number of recordings"
  ) +
  theme_bw()

# Select visits with HR CV below 10%
hr_low_cv_visits <- finapres_qc |>
  filter(
    Measurement == "HR_bpm",
    is.finite(CV_percent),
    CV_percent < 10
  ) |>  
  distinct(Subject, Stage)

# Plot CV distributions for all parameters in these visits
finapres_qc |>
  semi_join(hr_low_cv_visits, by = c("Subject", "Stage")) |>
  filter(is.finite(CV_percent)) |>
  ggplot(aes(x = CV_percent)) +
  geom_histogram(
    bins = 30,
    fill = "steelblue",
    colour = "white"
  ) +
  facet_wrap(~ Measurement, scales = "free", ncol = 2) +
  labs(
    title = "CV distributions in visits with HR CV <10%",
    x = "Within-window CV (%)",
    y = "Number of recordings"
  ) +
  theme_bw()



# Read original time series for review
review_data_list <- vector("list", nrow(plot_records))
for (i in seq_len(nrow(plot_records))) {
  record <- plot_records[i, ]
  raw <- read.csv2(
    file = record$file,
    skip = 7,
    dec = ".",
    na.strings = "",
    strip.white = TRUE,
    check.names = FALSE
  )
  raw <- raw[
    , !is.na(names(raw)) & names(raw) != "",
    drop = FALSE
  ]
  review_data_list[[i]] <- tibble(
    plot_group = record$plot_group,
    Subject = record$Subject,
    Stage = record$Stage,
    Measurement = record$Measurement,
    Time_s = raw[["Time(sec)"]],
    Value = raw[[2]]
  )
}
review_plot_data <- bind_rows(review_data_list)

# Plot one visit per group per PDF page
review_visits <- plot_records |>
  distinct(plot_group, Subject, Stage) |>
  arrange(plot_group, Subject, Stage)

pdf(
  file.path(qc_output_dir, "finapres_visit_review.pdf"),
  width = 11,
  height = 14
)

for (j in seq_len(nrow(review_visits))) {
  visit <- review_visits[j, ]

visit_data <- review_plot_data |>
  semi_join(visit, by = c("plot_group", "Subject", "Stage"))

visit_windows <- plot_records |>
  semi_join(visit, by = c("plot_group", "Subject", "Stage"))

p <-ggplot(visit_data, aes(x = Time_s, y = Value)) +
  geom_line(na.rm = TRUE) +
  geom_vline(
    data = visit_windows,
    aes(xintercept = start_s),
    colour = "blue", linetype = "dashed"
  ) +
  geom_vline(
    data = visit_windows,
    aes(xintercept = stop_s),
    colour = "red", linetype = "dashed"
  ) +
  facet_wrap(~ Measurement, scales = "free_y", ncol = 2) +
  labs(
   title = paste(visit$plot_group, visit$Subject, visit$Stage),
    x = "Time (s)", y = NULL,
    caption = "Blue: window start; red: window end."
  ) +
  theme_bw()  
  print(p)
}

dev.off()



# Tewameter quality checks ----
# Use the cleaning script's existing 7.5% threshold for review selection.
# This script does not apply or change exclusions.
cv_histogram <- tewameter_qc |>
  filter(is.finite(cv_pct)) |>
  ggplot(aes(x = cv_pct)) +
  geom_histogram(binwidth = 2, boundary = 0, fill = "#4C78A8", colour = "white") +
  labs(x = "Within-measurement CV (%)", y = "Number of measurements") +
  theme_classic()

cv_histogram

## Zoom in on the 0–15% CV range
cv_histogram +
  coord_cartesian(xlim = c(0, 15)) +
  scale_x_continuous(breaks = seq(0, 15, 1))


# Select days with at least one excluded measurement
review_days <- tewameter_qc |>
  filter(!retained_final) |>
  distinct(Subject, measurement_date) |>
  arrange(Subject, measurement_date)

nrow(review_days)

# Read the complete time series for one measurement
extract_tewl_curve <- function(file, measurement_id) {
  raw <- read_excel(file, sheet = "Raw Data")

  starts <- which(str_detect(names(raw), "^Measurement_"))
  ends <- c(starts[-1] - 1, ncol(raw))
  block <- match(measurement_id, names(raw)[starts])

  data <- raw[-1, starts[block]:ends[block]]
  names(data) <- as.character(raw[1, starts[block]:ends[block]])

  data |>
    transmute(
      elapsed_time_s = as.numeric(`Elapsed Time [s]`),
      tewl_g_m2_h = as.numeric(`TEWL [g/m²/h]`)
    ) |>
    filter(is.finite(elapsed_time_s))
}

# Plot all curves from days containing excluded measurements
pdf(
  file.path(qc_output_dir, "tewl_all_exclusion_review.pdf"),
  width = 11,
  height = 8
)

for (i in seq_len(nrow(review_days))) {
  day <- review_days[i, ]

  records <- tewameter_qc |>
    semi_join(day, by = c("Subject", "measurement_date")) |>
    arrange(source_file, measurement_number) |>
    mutate(
      reason = case_when(
        retained_final ~ "Retained",
        qc_status == "no_valid_data" ~ "No valid data in 35–55 s",
        qc_status == "insufficient_valid_records" ~
          "Fewer than 13 valid records",
        qc_status == "excluded_cv_over7.5" ~ "CV >7.5%",
        qc_status == "excluded_deviation_over20" ~
          "Deviation from daily median >20%",
        TRUE ~ qc_status
      ),
      curve_label = paste0(
        row_number(), ". ", measurement_id,
        " | ", reason, " | n=", n_valid
      ),
      curve_label = factor(curve_label, levels = curve_label)
    )

  curves <- map_dfr(seq_len(nrow(records)), function(j) {
    extract_tewl_curve(
      records$source_file[j],
      records$measurement_id[j]
    ) |>
      mutate(curve_label = records$curve_label[j])
  })

  p <- ggplot(
    curves,
    aes(
      x = elapsed_time_s,
      y = tewl_g_m2_h,
      colour = curve_label,
      group = curve_label
    )
  ) +
    annotate(
      "rect",
      xmin = 35, xmax = 55,
      ymin = -Inf, ymax = Inf,
      fill = "grey80", alpha = 0.4
    ) +
    geom_line(linewidth = 0.7, na.rm = TRUE) +
    geom_vline(
      xintercept = c(35, 55),
      linetype = "dotted",
      colour = "grey40"
    ) +
    geom_hline(
      yintercept = records$daily_median[1],
      linetype = "dashed",
      colour = "black",
      na.rm = TRUE
    ) +
    scale_colour_discrete(
      limits = levels(records$curve_label),
      drop = FALSE
    ) +
    expand_limits(x = c(0, 60)) +
    labs(
      title = paste0(
  day$Subject,
  " | ", records$StudyDay[1],
  " | Day ", records$Day[1]
),
subtitle = paste("Measurement date:", day$measurement_date),
      x = "Elapsed time (s)",
      y = "TEWL (g/m²/h)",
      colour = "Measurement and QC decision",
      caption = paste(
        "Shaded area: 35–55 s.",
        "Black dashed line: daily median before the 20% exclusion."
      )
    ) +
    theme_classic() +
    theme(
      legend.position = "bottom",
      legend.text = element_text(size = 8)
    ) +
    guides(colour = guide_legend(ncol = 1))

  print(p)
}

dev.off()