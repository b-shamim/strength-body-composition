# =============================================================================
# strength_body_composition_analysis.R
# Strength and Body Composition Analysis
#
# Author:  B. Shamim
# Dataset: strength-body-composition-data.csv
# Data Source: Shamim et al. Sports Med. 2018 Dec;48(12):2869-2883.
#
# Overview:
#   Analyses pre-to-post changes in body composition, muscle thickness,
#   strength, and aerobic capacity across three training conditions:
#   Concurrent, Endurance, and Resistance.
#
# Outcome measures:
#   Body composition — Weight (kg), BMI (kg/m²), Body Fat (%), Lean Mass (kg)
#   Muscle thickness — Bicep Femoris (cm), Vastus Lateralis (cm)
#   Strength         — Leg Press 1RM (kg), IMTP (N), CMJ (cm)
#   Aerobic fitness  — VO2max (mL/kg/min), MAP (W)
#   Nutrition        — Energy intake (kJ)
#
#
# Outputs saved to:
#   ~/Documents/strength-body-composition/outputs/figures/
#   ~/Documents/strength-body-composition/outputs/tables/
# =============================================================================


# -----------------------------------------------------------------------------
# 0. SETUP
# -----------------------------------------------------------------------------

# Uncomment to install missing packages on first run
# install.packages(c("tidyverse", "janitor", "ggpubr", "patchwork"))

library(tidyverse)   # dplyr, ggplot2, tidyr, readr
library(janitor)     # clean_names()
library(ggpubr)      # ggscatter() with Pearson correlation
library(patchwork)   # combining multiple plots

setwd("~/Documents/strength-body-composition/data")

dir.create("~/Documents/strength-body-composition/outputs/figures",
           recursive = TRUE, showWarnings = FALSE)
dir.create("~/Documents/strength-body-composition/outputs/tables",
           recursive = TRUE, showWarnings = FALSE)

FIG_PATH <- "~/Documents/strength-body-composition/outputs/figures/"
TAB_PATH <- "~/Documents/strength-body-composition/outputs/tables/"

# Condition colours
COND_COLOURS <- c(
  "Concurrent" = "#1B6B7B",
  "Endurance"  = "#C47A1E",
  "Resistance" = "#8B1A2E"
)

# Shared ggplot theme
THEME <- theme_minimal(base_size = 12) +
  theme(
    panel.background = element_blank(),
    axis.line        = element_line(colour = "black"),
    legend.position  = "bottom",
    plot.title       = element_text(face = "bold", size = 13),
    plot.subtitle    = element_text(colour = "grey40", size = 10),
    strip.text       = element_text(face = "bold")
  )


# -----------------------------------------------------------------------------
# 1. LOAD DATA
# -----------------------------------------------------------------------------

df_raw <- read_csv("strength-body-composition-data.csv",
                   show_col_types = FALSE)

cat("=== Raw data ===\n")
cat("Rows:", nrow(df_raw), "| Columns:", ncol(df_raw), "\n")
cat("Groups:", paste(unique(df_raw$Group), collapse = ", "), "\n\n")


# -----------------------------------------------------------------------------
# 2. CLEAN DATA
# -----------------------------------------------------------------------------

df <- df_raw %>%
  clean_names() %>%
  mutate(
    group = factor(group, levels = c("Concurrent", "Endurance", "Resistance")),
    id    = factor(id)
  )

cat("=== Cleaned data ===\n")
cat("Columns:", paste(names(df), collapse = ", "), "\n\n")

# Check for missing values
missing <- colSums(is.na(df))
if (any(missing > 0)) {
  cat("Missing values:\n")
  print(missing[missing > 0])
} else {
  cat("No missing values detected.\n\n")
}


# -----------------------------------------------------------------------------
# 3. CALCULATE PERCENTAGE CHANGE
# -----------------------------------------------------------------------------
# Percentage change = ((post - pre) / pre) * 100
# Positive values = increase; Negative values = decrease

pct_change <- function(pre, post) {
  ((post - pre) / pre) * 100
}

df <- df %>%
  mutate(
    # Body composition
    pct_weight     = pct_change(weight_pre,           weight_post),
    pct_bmi        = pct_change(bmi_pre,              bmi_post),
    pct_body_fat   = pct_change(body_fat_percent_pre, body_fat_percent_post),
    pct_lean_mass  = pct_change(lean_mass_pre,        lean_mass_post),

    # Muscle thickness
    pct_bicep_fem  = pct_change(bicep_fem_thickness_pre,
                                bicep_fem_thickness_post),
    pct_vl         = pct_change(vastus_lateralis_thickness_pre,
                                vastus_lateralis_thickness_post),

    # Strength
    pct_leg_press  = pct_change(leg_press_1rm_pre,  leg_press_1rm_post),
    pct_cmj        = pct_change(cmj_pre,            cmj_post),
    pct_imtp       = pct_change(imtp_pre,           imtp_post),

    # Aerobic fitness
    pct_vo2        = pct_change(vo2_pre,  vo2_post),
    pct_map        = pct_change(map_pre,  map_post)
  )

cat("Percentage change columns added.\n\n")


# -----------------------------------------------------------------------------
# 4. SUMMARY TABLES
# -----------------------------------------------------------------------------

# Helper: mean ± SD per group for a set of variables
summarise_vars <- function(data, vars) {
  data %>%
    select(group, all_of(vars)) %>%
    pivot_longer(-group, names_to = "variable", values_to = "value") %>%
    group_by(group, variable) %>%
    summarise(
      n    = n(),
      mean = round(mean(value, na.rm = TRUE), 2),
      sd   = round(sd(value,   na.rm = TRUE), 2),
      .groups = "drop"
    )
}

# Absolute pre/post summary
abs_vars <- c(
  "weight_pre", "weight_post",
  "bmi_pre", "bmi_post",
  "body_fat_percent_pre", "body_fat_percent_post",
  "lean_mass_pre", "lean_mass_post",
  "bicep_fem_thickness_pre", "bicep_fem_thickness_post",
  "vastus_lateralis_thickness_pre", "vastus_lateralis_thickness_post",
  "leg_press_1rm_pre", "leg_press_1rm_post",
  "cmj_pre", "cmj_post",
  "imtp_pre", "imtp_post",
  "vo2_pre", "vo2_post",
  "map_pre", "map_post"
)

# Percentage change summary
pct_vars <- c(
  "pct_weight", "pct_bmi", "pct_body_fat", "pct_lean_mass",
  "pct_bicep_fem", "pct_vl",
  "pct_leg_press", "pct_cmj", "pct_imtp",
  "pct_vo2", "pct_map"
)

summary_abs <- summarise_vars(df, abs_vars)
summary_pct <- summarise_vars(df, pct_vars)

write_csv(summary_abs, paste0(TAB_PATH, "summary_absolute.csv"))
write_csv(summary_pct, paste0(TAB_PATH, "summary_pct_change.csv"))
cat("Tables saved.\n\n")


# -----------------------------------------------------------------------------
# 5. VISUALISATIONS — BAR CHARTS (PRE vs POST)
# -----------------------------------------------------------------------------
# Each chart shows pre and post means side by side, coloured by timepoint,
# faceted by condition.

cat("=== Generating bar charts ===\n")

# Helper: pivot pre/post to long, compute group means, draw bar chart
make_pre_post_bar <- function(data, pre_col, post_col,
                               y_label, plot_title) {

  # Pivot to long format
  long <- data %>%
    select(id, group, all_of(c(pre_col, post_col))) %>%
    pivot_longer(
      cols      = all_of(c(pre_col, post_col)),
      names_to  = "timepoint",
      values_to = "value"
    ) %>%
    mutate(
      timepoint = if_else(str_detect(timepoint, "_pre$"), "Pre", "Post"),
      timepoint = factor(timepoint, levels = c("Pre", "Post"))
    )

  # Group summary
  summary <- long %>%
    group_by(group, timepoint) %>%
    summarise(mean = mean(value, na.rm = TRUE),
              sd   = sd(value,   na.rm = TRUE),
              .groups = "drop")

  ggplot(summary, aes(x = timepoint, y = mean, fill = timepoint)) +
    facet_wrap(~ group, strip.position = "bottom") +
    geom_col(position = position_dodge(0.7),
             alpha = 0.85, width = 0.6) +
    geom_errorbar(
      aes(ymin = mean, ymax = mean + sd),
      width     = 0.2,
      position  = position_dodge(0.7),
      linewidth = 0.7
    ) +
    scale_fill_manual(
      values = c("Pre" = "#6BAED6", "Post" = "#2171B5"),
      name   = "Timepoint"
    ) +
    labs(title = plot_title, x = NULL, y = y_label) +
    THEME +
    theme(strip.placement = "outside")
}

# ── Body composition ──────────────────────────────────────────────────────────

ggsave(paste0(FIG_PATH, "01_weight_bar.png"),
       make_pre_post_bar(df, "weight_pre", "weight_post",
                         "Body Weight (kg)", "Body Weight — Pre vs Post"),
       width = 10, height = 5, dpi = 150)

ggsave(paste0(FIG_PATH, "02_bmi_bar.png"),
       make_pre_post_bar(df, "bmi_pre", "bmi_post",
                         expression("BMI (kg/m"^2*")"),
                         "BMI — Pre vs Post"),
       width = 10, height = 5, dpi = 150)

ggsave(paste0(FIG_PATH, "03_body_fat_bar.png"),
       make_pre_post_bar(df, "body_fat_percent_pre", "body_fat_percent_post",
                         "Body Fat (%)", "Body Fat — Pre vs Post"),
       width = 10, height = 5, dpi = 150)

ggsave(paste0(FIG_PATH, "04_lean_mass_bar.png"),
       make_pre_post_bar(df, "lean_mass_pre", "lean_mass_post",
                         "Lean Mass (kg)", "Lean Mass — Pre vs Post"),
       width = 10, height = 5, dpi = 150)

cat("Saved: 01–04 Body composition bars\n")

# ── Muscle thickness ──────────────────────────────────────────────────────────

ggsave(paste0(FIG_PATH, "05_bicep_fem_bar.png"),
       make_pre_post_bar(df,
                         "bicep_fem_thickness_pre",
                         "bicep_fem_thickness_post",
                         "Bicep Femoris Thickness (cm)",
                         "Bicep Femoris Thickness — Pre vs Post"),
       width = 10, height = 5, dpi = 150)

ggsave(paste0(FIG_PATH, "06_vl_bar.png"),
       make_pre_post_bar(df,
                         "vastus_lateralis_thickness_pre",
                         "vastus_lateralis_thickness_post",
                         "Vastus Lateralis Thickness (cm)",
                         "Vastus Lateralis Thickness — Pre vs Post"),
       width = 10, height = 5, dpi = 150)

cat("Saved: 05–06 Muscle thickness bars\n")

# ── Strength ──────────────────────────────────────────────────────────────────

ggsave(paste0(FIG_PATH, "07_leg_press_bar.png"),
       make_pre_post_bar(df, "leg_press_1rm_pre", "leg_press_1rm_post",
                         "Leg Press 1RM (kg)",
                         "Leg Press 1RM — Pre vs Post"),
       width = 10, height = 5, dpi = 150)

ggsave(paste0(FIG_PATH, "08_cmj_bar.png"),
       make_pre_post_bar(df, "cmj_pre", "cmj_post",
                         "CMJ Height (cm)",
                         "Countermovement Jump — Pre vs Post"),
       width = 10, height = 5, dpi = 150)

ggsave(paste0(FIG_PATH, "09_imtp_bar.png"),
       make_pre_post_bar(df, "imtp_pre", "imtp_post",
                         "IMTP Peak Force (N)",
                         "IMTP — Pre vs Post"),
       width = 10, height = 5, dpi = 150)

cat("Saved: 07–09 Strength bars\n")

# ── Aerobic fitness ───────────────────────────────────────────────────────────

ggsave(paste0(FIG_PATH, "10_vo2_bar.png"),
       make_pre_post_bar(df, "vo2_pre", "vo2_post",
                         expression("VO"[2]*"max (mL/kg/min)"),
                         expression("VO"[2]*"max — Pre vs Post")),
       width = 10, height = 5, dpi = 150)

ggsave(paste0(FIG_PATH, "11_map_bar.png"),
       make_pre_post_bar(df, "map_pre", "map_post",
                         "MAP (W)",
                         "Maximal Aerobic Power — Pre vs Post"),
       width = 10, height = 5, dpi = 150)

cat("Saved: 10–11 Aerobic fitness bars\n")


# -----------------------------------------------------------------------------
# 6. VISUALISATIONS — PERCENTAGE CHANGE BAR CHARTS
# -----------------------------------------------------------------------------
# Shows mean % change from pre to post per condition.

cat("\n=== Generating % change bar charts ===\n")

make_pct_bar <- function(data, pct_col, y_label, plot_title) {

  summary <- data %>%
    group_by(group) %>%
    summarise(
      mean = mean(.data[[pct_col]], na.rm = TRUE),
      sd   = sd(.data[[pct_col]],   na.rm = TRUE),
      .groups = "drop"
    )

  ggplot(summary, aes(x = group, y = mean, fill = group)) +
    geom_col(alpha = 0.85, width = 0.6) +
    geom_errorbar(
      aes(ymin = mean, ymax = mean + sd),
      width = 0.25, linewidth = 0.7
    ) +
    geom_hline(yintercept = 0, linetype = "dashed",
               colour = "grey50", linewidth = 0.5) +
    scale_fill_manual(values = COND_COLOURS, name = "Condition") +
    labs(
      title    = plot_title,
      subtitle = "Mean ± SD; dashed line = no change",
      x        = NULL,
      y        = y_label
    ) +
    THEME +
    theme(legend.position = "none")
}

pct_specs <- list(
  list("pct_weight",    "% Change",   "Weight — % Change",         "12"),
  list("pct_bmi",       "% Change",   "BMI — % Change",            "13"),
  list("pct_body_fat",  "% Change",   "Body Fat — % Change",       "14"),
  list("pct_lean_mass", "% Change",   "Lean Mass — % Change",      "15"),
  list("pct_bicep_fem", "% Change",   "Bicep Femoris — % Change",  "16"),
  list("pct_vl",        "% Change",   "Vastus Lateralis — % Change","17"),
  list("pct_leg_press", "% Change",   "Leg Press 1RM — % Change",  "18"),
  list("pct_cmj",       "% Change",   "CMJ Height — % Change",     "19"),
  list("pct_imtp",      "% Change",   "IMTP — % Change",           "20"),
  list("pct_vo2",       "% Change",   "VO2max — % Change",         "21"),
  list("pct_map",       "% Change",   "MAP — % Change",            "22")
)

for (spec in pct_specs) {
  p <- make_pct_bar(df, spec[[1]], spec[[2]], spec[[3]])
  ggsave(paste0(FIG_PATH, spec[[4]], "_", spec[[1]], "_bar.png"),
         p, width = 7, height = 5, dpi = 150)
}
cat("Saved: 12–22 % change bar charts\n")


# -----------------------------------------------------------------------------
# 7. VISUALISATIONS — OVERVIEW PANELS
# -----------------------------------------------------------------------------

cat("\n=== Generating overview panels ===\n")

# ── 7a. % change — body composition overview ──────────────────────────────────

p_bc_pct <- df %>%
  select(group, pct_weight, pct_bmi, pct_body_fat, pct_lean_mass) %>%
  pivot_longer(-group, names_to = "variable", values_to = "pct") %>%
  mutate(variable = recode(variable,
    pct_weight   = "Weight (kg)",
    pct_bmi      = "BMI (kg/m²)",
    pct_body_fat = "Body Fat (%)",
    pct_lean_mass= "Lean Mass (kg)"
  )) %>%
  group_by(group, variable) %>%
  summarise(mean = mean(pct, na.rm = TRUE),
            sd   = sd(pct,   na.rm = TRUE),
            .groups = "drop") %>%
  ggplot(aes(x = group, y = mean, fill = group)) +
  facet_wrap(~ variable, scales = "free_y") +
  geom_col(alpha = 0.85, width = 0.6) +
  geom_errorbar(aes(ymin = mean, ymax = mean + sd),
                width = 0.25, linewidth = 0.7) +
  geom_hline(yintercept = 0, linetype = "dashed",
             colour = "grey50", linewidth = 0.5) +
  scale_fill_manual(values = COND_COLOURS, name = "Condition") +
  labs(title    = "Body Composition — % Change by Condition",
       subtitle = "Mean ± SD",
       x = NULL, y = "% Change") +
  THEME +
  theme(axis.text.x = element_text(angle = 30, hjust = 1),
        legend.position = "none")

ggsave(paste0(FIG_PATH, "23_body_composition_pct_overview.png"),
       p_bc_pct, width = 10, height = 7, dpi = 150)
cat("Saved: 23_body_composition_pct_overview.png\n")

# ── 7b. % change — strength and fitness overview ──────────────────────────────

p_str_pct <- df %>%
  select(group, pct_bicep_fem, pct_vl,
         pct_leg_press, pct_cmj, pct_imtp,
         pct_vo2, pct_map) %>%
  pivot_longer(-group, names_to = "variable", values_to = "pct") %>%
  mutate(variable = recode(variable,
    pct_bicep_fem  = "Bicep Fem (cm)",
    pct_vl         = "Vast. Lat. (cm)",
    pct_leg_press  = "Leg Press 1RM (kg)",
    pct_cmj        = "CMJ (cm)",
    pct_imtp       = "IMTP (N)",
    pct_vo2        = "VO2max (mL/kg/min)",
    pct_map        = "MAP (W)"
  )) %>%
  group_by(group, variable) %>%
  summarise(mean = mean(pct, na.rm = TRUE),
            sd   = sd(pct,   na.rm = TRUE),
            .groups = "drop") %>%
  ggplot(aes(x = group, y = mean, fill = group)) +
  facet_wrap(~ variable, scales = "free_y", ncol = 4) +
  geom_col(alpha = 0.85, width = 0.6) +
  geom_errorbar(aes(ymin = mean, ymax = mean + sd),
                width = 0.25, linewidth = 0.7) +
  geom_hline(yintercept = 0, linetype = "dashed",
             colour = "grey50", linewidth = 0.5) +
  scale_fill_manual(values = COND_COLOURS, name = "Condition") +
  labs(title    = "Strength, Muscle Thickness & Fitness — % Change by Condition",
       subtitle = "Mean ± SD",
       x = NULL, y = "% Change") +
  THEME +
  theme(axis.text.x = element_text(angle = 30, hjust = 1),
        legend.position = "none")

ggsave(paste0(FIG_PATH, "24_strength_fitness_pct_overview.png"),
       p_str_pct, width = 13, height = 8, dpi = 150)
cat("Saved: 24_strength_fitness_pct_overview.png\n")

# ── 7c. Individual subject trajectories — Lean Mass and Leg Press ─────────────

p_traj_lean <- df %>%
  select(id, group, lean_mass_pre, lean_mass_post) %>%
  pivot_longer(c(lean_mass_pre, lean_mass_post),
               names_to = "timepoint", values_to = "value") %>%
  mutate(timepoint = if_else(str_detect(timepoint, "_pre$"), "Pre", "Post"),
         timepoint = factor(timepoint, levels = c("Pre", "Post"))) %>%
  ggplot(aes(x = timepoint, y = value,
             group = id, colour = group)) +
  facet_wrap(~ group) +
  geom_line(alpha = 0.6, linewidth = 0.7) +
  geom_point(size = 2.5, alpha = 0.8) +
  scale_colour_manual(values = COND_COLOURS, name = "Condition") +
  labs(title    = "Individual Lean Mass Trajectories",
       subtitle = "Each line = one subject",
       x = NULL, y = "Lean Mass (kg)") +
  THEME + theme(legend.position = "none")

p_traj_lp <- df %>%
  select(id, group, leg_press_1rm_pre, leg_press_1rm_post) %>%
  pivot_longer(c(leg_press_1rm_pre, leg_press_1rm_post),
               names_to = "timepoint", values_to = "value") %>%
  mutate(timepoint = if_else(str_detect(timepoint, "_pre$"), "Pre", "Post"),
         timepoint = factor(timepoint, levels = c("Pre", "Post"))) %>%
  ggplot(aes(x = timepoint, y = value,
             group = id, colour = group)) +
  facet_wrap(~ group) +
  geom_line(alpha = 0.6, linewidth = 0.7) +
  geom_point(size = 2.5, alpha = 0.8) +
  scale_colour_manual(values = COND_COLOURS, name = "Condition") +
  labs(title    = "Individual Leg Press 1RM Trajectories",
       subtitle = "Each line = one subject",
       x = NULL, y = "Leg Press 1RM (kg)") +
  THEME + theme(legend.position = "none")

ggsave(paste0(FIG_PATH, "25_trajectories_lean_mass_leg_press.png"),
       p_traj_lean / p_traj_lp,
       width = 10, height = 9, dpi = 150)
cat("Saved: 25_trajectories_lean_mass_leg_press.png\n")


# -----------------------------------------------------------------------------
# 8. VISUALISATIONS — CORRELATION / REGRESSION PLOTS
# -----------------------------------------------------------------------------
# All regressions use % change values so units are comparable.
# Separate scatter per condition, Pearson r annotated.

cat("\n=== Generating correlation plots ===\n")

make_scatter <- function(data, x, y, x_label, y_label) {
  ggscatter(data, x = x, y = y,
            add        = "reg.line",
            conf.int   = TRUE,
            cor.coef   = TRUE,
            cor.method = "pearson",
            color      = "group",
            shape      = "group",
            palette    = COND_COLOURS,
            xlab       = x_label,
            ylab       = y_label) +
    THEME
}

# ── 8a. Energy intake vs % change outcomes ────────────────────────────────────
# Energy is not a pre/post variable — used as a covariate

p_e_lean <- make_scatter(df, "energy", "pct_lean_mass",
  "Energy Intake (kJ)", "Lean Mass % Change")

p_e_lp <- make_scatter(df, "energy", "pct_leg_press",
  "Energy Intake (kJ)", "Leg Press 1RM % Change")

p_e_vo2 <- make_scatter(df, "energy", "pct_vo2",
  "Energy Intake (kJ)", "VO2max % Change")

p_e_bf <- make_scatter(df, "energy", "pct_body_fat",
  "Energy Intake (kJ)", "Body Fat % Change")

fig_energy <- (p_e_lean | p_e_lp) / (p_e_vo2 | p_e_bf) +
  plot_annotation(title   = "Energy Intake vs % Change in Key Outcomes",
                  caption = "Pearson r with 95% CI")

ggsave(paste0(FIG_PATH, "26_corr_energy_vs_pct_outcomes.png"),
       fig_energy, width = 12, height = 9, dpi = 150)
cat("Saved: 26_corr_energy_vs_pct_outcomes.png\n")

# ── 8b. Body composition vs strength % change ─────────────────────────────────

p_lean_lp <- make_scatter(df, "pct_lean_mass", "pct_leg_press",
  "Lean Mass % Change", "Leg Press 1RM % Change")

p_lean_imtp <- make_scatter(df, "pct_lean_mass", "pct_imtp",
  "Lean Mass % Change", "IMTP % Change")

p_lean_cmj <- make_scatter(df, "pct_lean_mass", "pct_cmj",
  "Lean Mass % Change", "CMJ % Change")

p_bf_lp <- make_scatter(df, "pct_body_fat", "pct_leg_press",
  "Body Fat % Change", "Leg Press 1RM % Change")

fig_comp_str <- (p_lean_lp | p_lean_imtp | p_lean_cmj) /
                (p_bf_lp   | plot_spacer() | plot_spacer()) +
  plot_annotation(title   = "Body Composition vs Strength % Change",
                  caption = "Pearson r with 95% CI")

ggsave(paste0(FIG_PATH, "27_corr_composition_vs_strength.png"),
       fig_comp_str, width = 14, height = 9, dpi = 150)
cat("Saved: 27_corr_composition_vs_strength.png\n")

# ── 8c. Muscle thickness vs strength % change ─────────────────────────────────

p_vl_lp <- make_scatter(df, "pct_vl", "pct_leg_press",
  "Vastus Lateralis % Change", "Leg Press 1RM % Change")

p_vl_imtp <- make_scatter(df, "pct_vl", "pct_imtp",
  "Vastus Lateralis % Change", "IMTP % Change")

p_bf_vl <- make_scatter(df, "pct_bicep_fem", "pct_leg_press",
  "Bicep Femoris % Change", "Leg Press 1RM % Change")

p_bf_cmj <- make_scatter(df, "pct_bicep_fem", "pct_cmj",
  "Bicep Femoris % Change", "CMJ % Change")

fig_thick_str <- (p_vl_lp | p_vl_imtp) / (p_bf_vl | p_bf_cmj) +
  plot_annotation(title   = "Muscle Thickness vs Strength % Change",
                  caption = "Pearson r with 95% CI")

ggsave(paste0(FIG_PATH, "28_corr_thickness_vs_strength.png"),
       fig_thick_str, width = 12, height = 9, dpi = 150)
cat("Saved: 28_corr_thickness_vs_strength.png\n")

# ── 8d. Aerobic fitness vs strength % change ──────────────────────────────────

p_vo2_lp <- make_scatter(df, "pct_vo2", "pct_leg_press",
  "VO2max % Change", "Leg Press 1RM % Change")

p_vo2_cmj <- make_scatter(df, "pct_vo2", "pct_cmj",
  "VO2max % Change", "CMJ % Change")

p_map_lp <- make_scatter(df, "pct_map", "pct_leg_press",
  "MAP % Change", "Leg Press 1RM % Change")

p_map_lean <- make_scatter(df, "pct_map", "pct_lean_mass",
  "MAP % Change", "Lean Mass % Change")

fig_aero_str <- (p_vo2_lp | p_vo2_cmj) / (p_map_lp | p_map_lean) +
  plot_annotation(title   = "Aerobic Fitness vs Strength & Composition % Change",
                  caption = "Pearson r with 95% CI")

ggsave(paste0(FIG_PATH, "29_corr_aerobic_vs_strength.png"),
       fig_aero_str, width = 12, height = 9, dpi = 150)
cat("Saved: 29_corr_aerobic_vs_strength.png\n")

# ── 8e. Pre values vs % change — who responds most? ───────────────────────────
# Do participants with lower baseline values show greater relative improvement?

p_pre_lp <- make_scatter(df, "leg_press_1rm_pre", "pct_leg_press",
  "Baseline Leg Press 1RM (kg)", "Leg Press 1RM % Change")

p_pre_vo2 <- make_scatter(df, "vo2_pre", "pct_vo2",
  expression("Baseline VO"[2]*"max (mL/kg/min)"), "VO2max % Change")

p_pre_lean <- make_scatter(df, "lean_mass_pre", "pct_lean_mass",
  "Baseline Lean Mass (kg)", "Lean Mass % Change")

p_pre_bf <- make_scatter(df, "body_fat_percent_pre", "pct_body_fat",
  "Baseline Body Fat (%)", "Body Fat % Change")

fig_pre_pct <- (p_pre_lp | p_pre_vo2) / (p_pre_lean | p_pre_bf) +
  plot_annotation(
    title    = "Baseline Values vs % Change — Does Starting Point Predict Response?",
    subtitle = "A negative r suggests regression to the mean (lower baseline → greater gain)",
    caption  = "Pearson r with 95% CI"
  )

ggsave(paste0(FIG_PATH, "30_corr_baseline_vs_pct_change.png"),
       fig_pre_pct, width = 12, height = 9, dpi = 150)
cat("Saved: 30_corr_baseline_vs_pct_change.png\n")


# -----------------------------------------------------------------------------
# 9. DONE
# -----------------------------------------------------------------------------

cat("\n=================================================\n")
cat("  Analysis complete.\n")
cat(sprintf("  Figures: %sfigures/  (30 PNG files)\n", "outputs/"))
cat(sprintf("  Tables:  %stables/   (2 CSV files)\n",  "outputs/"))
cat("=================================================\n")
