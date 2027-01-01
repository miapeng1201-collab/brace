# Exploratory plots
# X. Peng

# Libraries ----
library(tidyverse)

# Output directory ----
exploratory_output_dir <- "results/02_descriptive_analysis/exploratory_plots"
dir.create( exploratory_output_dir, recursive = TRUE, showWarnings = FALSE )

# Open data ----
daily_bp <- readRDS( "data/processed_data/02_blood_pressure/daily_blood_pressure_clean.RDS" ) 
baseline_data <- readRDS( "results/02_descriptive_analysis/tables/baseline_data.RDS" )
finapres_all <- readRDS( "data/processed_data/03_finapress/finapres_final_results.RDS" )

# Function ----
# Define group colours
group_colours <- c( Control = "#264E70", Exercise = "#B45028", Exercise_Gravity = "#00786A" )
## Individual trajectories
plot_individual_trajectory <- function(data, metric, y_label) {
  data |>
    filter(outcome == .env$metric, between(Day, 1, 89)) |>
    mutate(Group = factor(Group, levels = names(group_colours))) |>
    arrange(Group, ID, Day) |>
    mutate(ID = fct_inorder(ID)) |>
    ggplot(aes(
      x = Day,
      y = value,
      colour = Group,
      group = ID
    )) +
    geom_vline(
      xintercept = c(14.5, 74.5),
      linetype = "dashed",
      colour = "grey55"
    ) +
    geom_line(linewidth = 0.45, na.rm = TRUE) +
    facet_wrap(~ ID, ncol = 4) +
    scale_colour_manual(
      values = group_colours,
      breaks = names(group_colours),
      labels = c("Control", "Exercise", "Exercise + AG")
    ) +scale_x_continuous(
  limits = c(1, 89),
  breaks = c(1, 15, 44, 75, 89),
  labels = c("-14", "1", "30", "0", "14"),
  sec.axis = dup_axis(
    name = NULL,
    breaks = c(7.5, 44.5, 82),
    labels = c("Baseline", "Bed rest", "Recovery")
  ) ) + labs(
  title = paste("Individual trajectories of", metric),
  x = "Day within study phase",
  y = y_label,
  colour = NULL
) +
theme_bw() +
theme(
  legend.position = "top",
  axis.text.x = element_text(angle = 0, hjust = 0.5),
  axis.text.x.top = element_text(size = 8, face = "bold"),
  axis.ticks.x.top = element_blank(),
  panel.grid.minor = element_blank() ) }
## Group mean trajectories
plot_group_trajectory <- function(data, metric, y_label) {
  data |>
    filter(outcome == .env$metric, between(Day, 1, 89)) |>
    mutate(Group = factor(Group, levels = names(group_colours))) |>
    group_by(Group, Day) |>
    summarise(
      n_valid = sum(!is.na(value)),
      mean_value = mean(value, na.rm = TRUE),
      .groups = "drop"
    ) |>
    ggplot(aes(
      x = Day,
      y = mean_value,
      colour = Group
    )) +
    geom_vline(
      xintercept = c(14.5, 74.5),
      linetype = "dashed",
      colour = "grey55"
    ) +
    geom_line(linewidth = 0.8) +
    scale_colour_manual(
      values = group_colours,
      breaks = names(group_colours),
      labels = c("Control", "Exercise", "Exercise + AG")
    ) +
    scale_x_continuous(
      limits = c(1, 89),
      breaks = c(1, 15, 44, 75, 89),
      labels = c("-14", "1", "30", "0", "14"),
      sec.axis = dup_axis(
        name = NULL,
        breaks = c(7.5, 44.5, 82),
        labels = c("Baseline", "Bed rest", "Recovery")
      )
    ) +
    labs(
      title = paste("Group mean trajectories of", metric),
      x = "Day within study phase",
      y = y_label,
      colour = NULL
    ) +
    theme_bw() +
    theme(
      legend.position = "top",
      axis.text.x.top = element_text(face = "bold"),
      axis.ticks.x.top = element_blank(),
      panel.grid.minor = element_blank()
    )
}
## Change from baseline
plot_group_change <- function(data, metric, y_label) {
  d <- data |>
    filter(outcome == .env$metric, is.finite(baseline))
  ref <- d |>
    distinct(ID, Group) |>
    mutate(Day = 14, delta = 0)
  d |>
    filter(between(Day, 15, 89)) |>
    bind_rows(ref) |>
    group_by(Group, Day) |>
    summarise(
      n_valid = sum(!is.na(delta)),
      mean_delta = mean(delta, na.rm = TRUE),
      .groups = "drop"
    ) |>
    ggplot(aes(
      x = Day,
      y = mean_delta,
      colour = Group
    )) +
    geom_hline(
      yintercept = 0,
      linetype = "dotted"
    ) +
    geom_vline(
      xintercept = 74.5,
      linetype = "dashed",
      colour = "grey55"
    ) +
    geom_line(linewidth = 0.8) +
    annotate("point", x = 14, y = 0, size = 2) +
    scale_colour_manual(
      values = group_colours,
      breaks = names(group_colours),
      labels = c("Control", "Exercise", "Exercise + AG")
    ) +
    scale_x_continuous(
      breaks = c(14, 15, 29, 44, 59, 74, 75, 82, 89),
      labels = c(
        "Baseline", "\nHDT1", "HDT15", "HDT30", "HDT45", "HDT60", "\nR+0", "R+7", "R+14"
      )
    ) +
    labs(
      title = paste("Mean change in morning", metric, "from baseline"),
      x = NULL,
      y = y_label,
      colour = NULL
    ) +
    theme_bw() +
    theme(
      legend.position = "top",
      panel.grid.minor = element_blank() ) }
## BP ----
## Prepare longitudinal data
bp_long <- daily_bp |>
  filter(between(Day, 1, 89)) |>
  select(
    ID, Group, StudyDay, Day,SBP_AM, DBP_AM, MAP_AM, HR_AM
  ) |>
  mutate(
    phase = case_when(
      Day <= 14 ~ "Baseline",
      Day <= 74 ~ "Intervention",
      TRUE ~ "Recovery" )
  ) |>pivot_longer(
    cols = ends_with("_AM"),
    names_to = "outcome",
    names_pattern = "(.*)_AM",
    values_to = "value"
  ) |>
  mutate(
    outcome = factor(
      outcome,
      levels = c("SBP", "DBP", "MAP", "HR")
    ) ) |> arrange(ID, Day, outcome)

head(bp_long)

## Check longitudinal data
bp_long |>
  group_by(outcome) |>
  summarise(
    n_subjects = n_distinct(ID),
    n_days = n_distinct(Day),
    n_total = n(),
    n_missing = sum(is.na(value)),
    .groups = "drop" )#BRACE_O HDT1 HR No recording

## Individual trajectories
p_sbp_individual <- plot_individual_trajectory( bp_long, "SBP", "SBP (mmHg)" ) 
p_dbp_individual <- plot_individual_trajectory( bp_long, "DBP", "DBP (mmHg)" ) 
p_map_individual <- plot_individual_trajectory( bp_long, "MAP", "MAP (mmHg)" ) 
p_hr_individual <- plot_individual_trajectory( bp_long, "HR", "HR (beats/min)" )
p_sbp_individual
p_dbp_individual 
p_map_individual 
p_hr_individual 

## Group mean trajectories
p_sbp_group <- plot_group_trajectory(bp_long, "SBP", "SBP (mmHg)")
p_dbp_group <- plot_group_trajectory(bp_long, "DBP", "DBP (mmHg)")
p_map_group <- plot_group_trajectory(bp_long, "MAP", "MAP (mmHg)")
p_hr_group <- plot_group_trajectory(bp_long, "HR", "HR (beats/min)")
p_sbp_group
p_dbp_group
p_map_group
p_hr_group
## Change from baseline
# Extract individual baseline values
bp_baseline <- baseline_data |>
  select(ID, Group, SBP, DBP, MAP, HR) |>
  pivot_longer(
    cols = c(SBP, DBP, MAP, HR),
    names_to = "outcome",
    values_to = "baseline"
  )
# Calculate changes from individual baseline
bp_change <- bp_long |>
  left_join(
    bp_baseline,
    by = c("ID", "Group", "outcome"),
    relationship = "many-to-one"
  ) |>
  mutate(
    delta = value - baseline
  )
head(bp_change)
# Check baseline matching and missing values
bp_change |>
  summarise(
    n_total = n(),
    n_missing_baseline = sum(is.na(baseline)),
    n_missing_delta = sum(is.na(delta))
  )
# Plot changes from baseline
p_sbp_change <- plot_group_change(bp_change, "SBP", "ΔSBP (mmHg)")
p_dbp_change <- plot_group_change(bp_change, "DBP", "ΔDBP (mmHg)")
p_map_change <- plot_group_change(bp_change, "MAP", "ΔMAP (mmHg)")
p_hr_change <- plot_group_change(bp_change, "HR", "ΔHR (beats/min)")
p_sbp_change
p_dbp_change
p_map_change
p_hr_change

# Hemodynamic parameters ----
## Prepare longitudinal data
hemo_vars <- c( "SVI_ml_m_2", "CI_l_min_m_2", "SVRI_mmHg_s_ml_m_2" )
hemo_long <- finapres_all |>
  filter(
    Measurement %in% hemo_vars,
    between(Day, 1, 89)
  ) |>
  transmute(
    ID, Group, StudyDay, Day, Stage,
    outcome = str_remove(Measurement, "_.*"),
    value = Mean
  ) |>
  arrange(ID, Day, outcome)

head(hemo_long)
## Check longitudinal data
hemo_long |>
  group_by(outcome) |>
  summarise(
    n_subjects = n_distinct(ID),
    n_visits = n_distinct(Day),
    n_total = n(),
    n_missing = sum(is.na(value)),
    .groups = "drop"
  )
# Check missing measurements
hemo_long |> filter(is.na(value)) |> select(ID, Group, Stage, Day, outcome)
## Change from baseline

# Extract individual baseline values
hemo_baseline <- baseline_data |>
  select(ID, Group, all_of(hemo_vars)) |>
  pivot_longer(
    cols = all_of(hemo_vars),
    names_to = "outcome",
    names_pattern = "^([^_]+)_",
    values_to = "baseline"
  )

# Calculate changes from individual baseline
hemo_change <- hemo_long |>
  left_join(
    hemo_baseline,
    by = c("ID", "Group", "outcome"),
    relationship = "many-to-one"
  ) |>
  mutate(delta = value - baseline)

# Check baseline matching
hemo_change |>
  summarise(
    n_total = n(),
    n_missing_baseline = sum(is.na(baseline)),
    n_missing_delta = sum(is.na(delta))
  )
## Individual trajectories
## Individual trajectories
p_svi_individual <- plot_individual_trajectory(hemo_long, "SVI", "SVI (mL/m²)") +
  geom_point(size = 1, na.rm = TRUE)

p_ci_individual <- plot_individual_trajectory(hemo_long, "CI", "CI (L/min/m²)") +
  geom_point(size = 1, na.rm = TRUE)

p_svri_individual <- plot_individual_trajectory(hemo_long, "SVRI", "SVRI (mmHg·s·m²/mL)") +
  geom_point(size = 1, na.rm = TRUE)

p_svi_individual
p_ci_individual
p_svri_individual
## Group mean trajectories
# Extract measurement time points
hemo_visits <- hemo_long |> distinct(Day, Stage) |> arrange(Day)

# Define common plot layers
hemo_group_layers <- list(
  geom_point(size = 2),
  scale_x_continuous(breaks = hemo_visits$Day, labels = hemo_visits$Stage),
  labs(x = NULL) )

p_svi_group <- plot_group_trajectory(hemo_long, "SVI", "SVI (mL/m²)") + hemo_group_layers
p_ci_group <- plot_group_trajectory(hemo_long, "CI", "CI (L/min/m²)") + hemo_group_layers
p_svri_group <- plot_group_trajectory(hemo_long, "SVRI", "SVRI (mmHg·s·m²/mL)") + hemo_group_layers
p_svi_group
p_ci_group
p_svri_group

## Plot changes from baseline
# Extract post-baseline measurement time points
hemo_post <- hemo_visits |>
  filter(Day > 14) |>
  mutate(Stage = if_else(Day == 15, "\nHDT1", Stage))

# Define common plot layers
hemo_change_layers <- list(
  geom_point(data = ~ filter(.x, Day > 14), size = 2),
  scale_x_continuous(
    breaks = c(14, hemo_post$Day),
    labels = c("Baseline", hemo_post$Stage) ) )

p_svi_change <- plot_group_change(hemo_change, "SVI", "ΔSVI (mL/m²)") +
  hemo_change_layers + labs(title = "Mean change in SVI from baseline")

p_ci_change <- plot_group_change(hemo_change, "CI", "ΔCI (L/min/m²)") +
  hemo_change_layers + labs(title = "Mean change in CI from baseline")

p_svri_change <- plot_group_change(hemo_change, "SVRI", "ΔSVRI (mmHg·s·m²/mL)") +
  hemo_change_layers + labs(title = "Mean change in SVRI from baseline")

p_svi_change
p_ci_change
p_svri_change
# Transepidermal water loss ----

# Blood and plasma volume ----

# Fluid and sodium balance ----

# Save results ----
