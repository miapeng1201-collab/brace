# Comparisons of Finapres results with morning cuff BP and Luke's results
# X. Peng
# Compare Finapres blood pressure with morning cuff measurements.
# Compare recalculated SVI and CI with Luke's results.

# Libraries
library(tidyverse)
library(readxl)
#Output
comparison_output_dir <- "results/02_descriptive_analysis/luke_comparison"
dir.create(comparison_output_dir, recursive = TRUE, showWarnings = FALSE)

# Open data ----
finapres_all <- readRDS("data/processed_data/03_finapress/finapres_final_results.RDS")
daily_bp <- readRDS("data/processed_data/02_blood_pressure/daily_blood_pressure_clean.RDS")
Luke_fina <- read_excel("/Users/ree/Documents/01 my research/01 bed rest study/BRACE_ProjectTransfer_LJP/BRACE_Database/Finapress.xlsx")
luke_raw <- read_excel("/Users/ree/Documents/01 my research/01 bed rest study/BRACE_ProjectTransfer_LJP/BRACE_Database/Finapress.xlsx",sheet = "S_FINA_C1")
candidate_results <- readRDS( "data/processed_data/03_finapress/finapres_time_results.RDS")

finapres_bp <- finapres_all |>
  filter(Measurement %in% c("reSYS_mmHg", "reDIA_mmHg")) |>
  select(ID, Day, Measurement, Mean)

bp_comparison <- finapres_bp |>
  left_join(
    daily_bp |> select(ID, Day, systolic_AM_mean, diastolic_AM_mean,StudyDay),
    by = c("ID", "Day"),
    relationship = "many-to-one",
    na_matches = "never"
  ) |>
  mutate(
    AM_mean = if_else(
      Measurement == "reSYS_mmHg",
      systolic_AM_mean,
      diastolic_AM_mean
    ),
    difference = (AM_mean-Mean)/Mean* 100 
  ) |>
  select(ID, Day,StudyDay, Measurement, Finapres_mean = Mean, AM_mean, difference)

head(bp_comparison)

# 
bp_plot1 <- bp_comparison |>
  ggplot(aes(x = AM_mean, y = Finapres_mean)) +
  geom_point(alpha = 0.5) +
  geom_abline(
    intercept = 0,
    slope = 1,
    linetype = "dashed",
    colour = "red"
  ) +
  facet_wrap(~ Measurement) +
  coord_equal() +
  labs(
    x = "Morning BP (mmHg)",
    y = "Finapres BP (mmHg)"
  ) +
  theme_classic()

bp_plot1

bp_plot2 <- bp_comparison |>
  mutate(
    outside_20 = abs(Finapres_mean - AM_mean) > 0.20 * abs(AM_mean)
  ) |>
  ggplot(aes(x = AM_mean, y = Finapres_mean)) +
  geom_abline(
    intercept = 0, slope = c(0.8, 1.2),
    linetype = "dashed", colour = "steelblue"
  ) +
  geom_abline(
    intercept = 0, slope = 1,
    linetype = "dashed", colour = "red"
  ) +
  geom_point(aes(colour = outside_20), alpha = 0.6) +
  scale_colour_manual(
    values = c("FALSE" = "grey40", "TRUE" = "darkorange"),
    breaks = c("FALSE", "TRUE"),
    labels = c("Within 20%", "Outside 20%"),
    name = NULL
  ) +
  facet_wrap(~ Measurement) +
  coord_equal() +
  labs(x = "Morning BP (mmHg)", y = "Finapres BP (mmHg)") +
  theme_classic() +
  theme(legend.position = "bottom")

bp_plot2

#compare with Luke
# Differences exceeding 30% relative to Luke:
# B BDC12  I HDT7: retain the current results without changing the analysis window.
Luke_fina |>
  distinct(ID) |>
  mutate(Stage = sub("^[^_]+_", "", ID)) |>
  distinct(Stage) 

Luke_fina <- Luke_fina |>
  rename_with(
    ~ str_replace_all(.x, "[^A-Za-z0-9]+", "_") |>
      str_remove("_$")
  ) |> mutate(
  Stage = sub("^[^_]+_", "", ID),
  ID = paste0("BRACE_", Subject)
)
str(Luke_fina)
luke_svi_ci <- Luke_fina |>
  mutate(
    Stage = recode(
      Stage,
      "BDC10" = "BDC12",
      "BDC11" = "BDC12",
      "HDT56" = "HDT55"
    )
  ) |>
  select(ID,Stage,`SVI_ml_m_2`, `CI_l_min_m_2`) |>
  pivot_longer(
    cols = c(`SVI_ml_m_2`, `CI_l_min_m_2`),
    names_to = "Measurement",
    values_to = "Luke_mean"
  )
str(luke_svi_ci)

str(finapres_bp)
finapres_svi_ci <- finapres_all |>
  filter(Measurement %in% c("SVI_ml_m_2", "CI_l_min_m_2")) |>
  select(ID, stage_key,Measurement, Mean)

svi_ci_comparison <- finapres_svi_ci |>
  left_join(
    luke_svi_ci,
    by = c("ID", "stage_key" = "Stage", "Measurement"),
    relationship = "one-to-one",
    na_matches = "never"
  ) |>
  rename(Finapres_mean = Mean) |>
  mutate(difference = Finapres_mean - Luke_mean)

svi_ci_comparison |>
  group_by(Measurement) |>
  summarise(
    n_records = n(),
    n_pairs = sum(!is.na(Finapres_mean) & !is.na(Luke_mean)),
    .groups = "drop"
  )
  
svi_ci_plot <- svi_ci_comparison |>
  mutate(
    outside_20 = abs(Finapres_mean - Luke_mean) > 0.20 * abs(Luke_mean)
  ) |>
  ggplot(aes(x = Luke_mean, y = Finapres_mean)) +
  geom_abline(
    intercept = 0, slope = c(0.8, 1.2),
    linetype = "dashed", colour = "steelblue"
  ) +
  geom_abline(
    intercept = 0, slope = 1,
    linetype = "dashed", colour = "red"
  ) +
  geom_point(aes(colour = outside_20), alpha = 0.6) +
  scale_colour_manual(
    values = c("FALSE" = "grey40", "TRUE" = "darkorange"),
    breaks = c("FALSE", "TRUE"),
    labels = c("Within 20%", "Outside 20%"),
    name = NULL
  ) +
  facet_wrap(~ Measurement, scales = "free") +
  labs(x = "Luke", y = "Finapres") +
  theme_classic() +
  theme(legend.position = "bottom")

svi_ci_plot

# Inspect Luke's time series: B BDC12 and I HDT7 ----
luke_review_data <- luke_raw |>
  mutate(
    Stage = sub("^[^_]+_", "", ID),
    Stage = recode(
      Stage,
      "BDC10" = "BDC12",
      "BDC11" = "BDC12"
    )
  ) |>
  filter(
    (Subject == "B" & Stage == "BDC12") |
    (Subject == "I" & Stage == "HDT7")
  ) |>
  filter(is.finite(Time)) |>
  select(
    Subject, Stage, Time,
    `SV(ml)`, `CO(l/min)`,
    `SVI(ml/m^2)`, `CI(l/min/m^2)`,
    `SVR(mmHg*s/ml)`, `SVRI(mmHg,s/ml,m^2)`
  ) |>
  pivot_longer(
    cols = -c(Subject, Stage, Time),
    names_to = "Measurement",
    values_to = "Value"
  ) |>
  arrange(Subject, Stage, Measurement, Time)

luke_review_visits <- luke_review_data |>
  distinct(Subject, Stage)

for (i in seq_len(nrow(luke_review_visits))) {
  visit <- luke_review_visits[i, ]

  visit_data <- luke_review_data |>
    semi_join(visit, by = c("Subject", "Stage"))

  print(
    ggplot(visit_data, aes(x = Time, y = Value)) +
      geom_line(colour = "steelblue", linewidth = 0.4) +
      facet_wrap(~ Measurement, scales = "free_y", ncol = 2) +
      labs(
        title = paste("Luke:", visit$Subject, visit$Stage),
        x = "Time (s)",
        y = NULL
      ) +
      theme_bw()
  )
}

# Inspect current raw data: B BDC12 and I HDT7 ----
selected_records <- candidate_results |>
  filter(
    (Subject == "B" & stage_key == "BDC12") |
    (Subject == "I" & stage_key == "HDT7")
  ) |>
  filter(
    Measurement %in% c(
      "SV_ml", "SVI_ml_m_2",
      "CO_l_min", "CI_l_min_m_2",
      "SVR_mmHg_s_ml", "SVRI_mmHg_s_ml_m_2"
    )
  )

# Read the six original time series for each visit
selected_data_list <- vector("list", nrow(selected_records))

for (i in seq_len(nrow(selected_records))) {
  record <- selected_records[i, ]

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

  selected_data_list[[i]] <- tibble(
    Subject = record$Subject,
    Stage = record$Stage,
    Measurement = record$Measurement,
    Time_s = raw[["Time(sec)"]],
    Value = raw[[2]]
  )
}

selected_plot_data <- bind_rows(selected_data_list)

selected_visits <- selected_records |>
  distinct(Subject, Stage)

# Plot one visit per page in the plotting pane
for (j in seq_len(nrow(selected_visits))) {
  visit <- selected_visits[j, ]

  visit_data <- selected_plot_data |>
    semi_join(visit, by = c("Subject", "Stage"))

  visit_windows <- selected_records |>
    semi_join(visit, by = c("Subject", "Stage"))

  print(
    ggplot(visit_data, aes(x = Time_s, y = Value)) +
      geom_line(colour = "steelblue", linewidth = 0.4) +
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
      facet_wrap(
        ~ Measurement,
        scales = "free_y",
        ncol = 2
      ) +
      labs(
        title = paste("Current raw data:", visit$Subject, visit$Stage),
        x = "Time (s)",
        y = NULL,
        caption = "Blue: candidate window start; red: candidate window end."
      ) +
      theme_bw()
  )
}





