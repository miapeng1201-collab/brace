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

# Functions ----
read_finapres_raw <- function(file) {
  data <- read.csv2(
    file = file,
    skip = 7,
    dec = ".",
    na.strings = "",
    strip.white = TRUE,
    check.names = FALSE
  )
  data[, !is.na(names(data)) & names(data) != "", drop = FALSE]
}

extract_tewl_curve <- function(file, measurement_id) {
  raw_data <- read_excel(file, sheet = "Raw Data")

  starts <- which(str_detect(names(raw_data), "^Measurement_"))
  ends <- c(starts[-1] - 1, ncol(raw_data))

  block <- match(measurement_id, names(raw_data)[starts])

  columns <- starts[block]:ends[block]
  measurement <- raw_data[-1, columns]
  names(measurement) <- as.character(raw_data[1, columns])

  measurement |>
    transmute(
      elapsed_time_s = as.numeric(`Elapsed Time [s]`),
      tewl_g_m2_h = as.numeric(`TEWL [g/m²/h]`)
    ) |>
    filter(!is.na(elapsed_time_s)) |>
    mutate(
      source_file = file,
      measurement_id = measurement_id
    )
}

# Output directories ----
qc_output_dir <- "results/02_descriptive_analysis/measurement_quality_checks"
dir.create(qc_output_dir, recursive = TRUE, showWarnings = FALSE)

# Open data ----
finapres_qc <- readRDS("data/processed_data/03_finapress/finapres_time_results.RDS")
tewameter_qc <- readRDS("data/processed_data/04_tewameter/tewameter_qc.RDS")
review_records <- read_csv( "data/processed_data/03_finapress/finapres_review_records.csv")
cv_reference_records <- read_csv("data/processed_data/03_finapress/finapres_cv_reference_records.csv")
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

# Finapres quality checks ----

# Read original time series for review ----
plot_records <- bind_rows(
  review_records |>
    mutate(plot_group = "Review"),
  cv_reference_records |>
    mutate(plot_group = "Low CV reference")
)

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

tewl_cv_review <- tewameter_qc |>
  filter(is.finite(cv_pct), cv_pct > 7.5) |>
  mutate(review_id = row_number())

if (nrow(tewl_cv_review) > 0) {
  tewl_review_curves <- map_dfr(seq_len(nrow(tewl_cv_review)), function(i) {
    record <- tewl_cv_review[i, ]
    extract_tewl_curve(record$source_file, record$measurement_id) |>
      mutate(review_id = record$review_id, cv_pct = record$cv_pct)
  }) |>
    mutate(
      Subject = str_match(source_file, "/Tewameter/([^/]+)/")[, 2],
      visit_folder = str_match(source_file, "/Tewameter/[^/]+/([^/]+)/")[, 2],
      panel_label = paste0(review_id, ". ", Subject, " | Folder ", visit_folder,
                           " | ", measurement_id, "\nCV = ", round(cv_pct, 2), "%"),
      panel_label = factor(panel_label, levels = unique(panel_label))
    )

  pdf(file.path(qc_output_dir, "tewl_cv_over7.5_curve_review.pdf"), width = 11, height = 8)
  tryCatch({
    for (page in seq_len(ceiling(nrow(tewl_cv_review) / 6))) {
      page_ids <- seq.int((page - 1) * 6 + 1, min(page * 6, nrow(tewl_cv_review)))
      p <- tewl_review_curves |>
        filter(review_id %in% page_ids) |>
        ggplot(aes(x = elapsed_time_s, y = tewl_g_m2_h)) +
        annotate("rect", xmin = 35, xmax = 55, ymin = -Inf, ymax = Inf,
                 fill = "grey80", alpha = 0.5) +
        geom_line(colour = "#4C78A8", linewidth = 0.5, na.rm = TRUE) +
        geom_point(size = 0.7, na.rm = TRUE) +
        geom_vline(xintercept = c(35, 55), linetype = "dashed", colour = "grey50") +
        facet_wrap(~ panel_label, ncol = 2, scales = "free_y") +
        expand_limits(x = c(0, 60)) +
        labs(x = "Elapsed time (s)", y = "TEWL (g/m²/h)",
             caption = "Shaded area: analysis window, 35–55 s.") +
        theme_classic() +
        theme(strip.text = element_text(size = 9))
      print(p)
    }
  }, finally = dev.off())
} else {
  message("No Tewameter measurements exceed CV 7.5%.")
}

# Save review tables and CV plots ----
write_csv(review_records, file.path(qc_output_dir, "finapres_review_records.csv"))
write_csv(tewl_cv_review, file.path(qc_output_dir, "tewl_review_records.csv"))
ggsave("tewl_cv_distribution.png", plot = cv_histogram,
       path = qc_output_dir, width = 8, height = 5, dpi = 300)
ggsave("tewl_cv_distribution_zoom.png",
       plot = cv_histogram + coord_cartesian(xlim = c(0, 15)) +
         scale_x_continuous(breaks = seq(0, 15, 1)),
       path = qc_output_dir, width = 8, height = 5, dpi = 300)


