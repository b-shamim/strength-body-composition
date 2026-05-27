# strength-body-composition
Strength &amp; Body Composition Analysis

An exploratory analysis of pre-to-post changes in body composition, muscle
thickness, strength, and aerobic fitness across three exercise training
conditions: Concurrent, Endurance, and Resistance.

# Background
This project examines how different modes of exercise training affect a range
of physiological outcomes in a cohort of 32 participants. Outcome measures
span body composition (weight, BMI, body fat, lean mass), muscle architecture
(bicep femoris and vastus lateralis thickness), strength and power (leg press
1RM, countermovement jump, IMTP), and aerobic fitness (VO₂max, maximal aerobic
power). Energy intake (kJ) is included as a nutritional covariate.
The analysis is motivated by a practical question common in applied sport
science: do concurrent training programmes compromise strength and hypertrophy
adaptations compared to resistance-only training, and do they offer aerobic
fitness benefits comparable to endurance-only training?

# Dataset
Source: Shamim et al. Sports Med. 2018 Dec;48(12):2869-2883

A subset of data was selected from my published work to demonstrate how an
automated workflow can be applied to similar exercise training datasets.

# Tools
R · tidyverse · ggplot2 · ggpubr · patchwork · janitor

# How to Run
Clone or download this repository

Place strength-body-composition-data.csv in ~/Documents/strength-body-composition/data/

Open strength_body_composition_analysis.R in RStudio

Run the script — outputs are saved automatically to ~/Documents/strength-body-composition/outputs/

# Key Findings

Body Composition

All three conditions produced modest increases in body weight and lean mass.
Resistance training produced the largest weight gain (+4.3%), followed by
Concurrent (+3.9%) and Endurance (+2.7%). Lean mass increased similarly across
Concurrent (+3.8%) and Resistance (+3.8%), with a slightly smaller gain in
Endurance (+2.9%). Body fat percentage showed high variability within each
group, particularly in Concurrent (SD = 14.0%) and Resistance (SD = 12.9%),
limiting interpretation at the group level.

Muscle Thickness

Concurrent training produced the largest increase in vastus lateralis thickness
(+17.5%), exceeding both Resistance (+13.7%) and Endurance (+9.8%). Bicep
femoris thickness followed a similar pattern, with Concurrent (+7.0%) and
Resistance (+7.2%) showing comparable gains, while Endurance showed no
meaningful change (-0.3%). These findings suggest that concurrent training does
not compromise lower limb muscle hypertrophy relative to resistance-only
training in this cohort.

Strength and Power

Resistance training produced the largest leg press 1RM improvement (+33.4%),
followed by Concurrent (+23.7%) and Endurance (+3.8%). CMJ height improved
similarly in Concurrent and Resistance groups (+4.9% each), with Endurance
showing a slight decline (-0.8%). IMTP improvements were most pronounced in
the Concurrent group (+13.8%), though variability was high across all
conditions. Together, these results suggest that concurrent training preserves
most of the strength and power adaptations associated with resistance-only
training.

Aerobic Fitness

Endurance training produced the greatest VO₂max improvement (+9.8%), followed
by Concurrent (+3.6%). Resistance training showed a decline in VO₂max (-4.8%),
consistent with the absence of aerobic stimulus in that condition. MAP
improvements were largest in Endurance (+16.5%) and Concurrent (+13.9%)
groups, with Resistance declining (-4.4%). These findings confirm that
concurrent training retains meaningful aerobic adaptations compared to
endurance-only training.

Energy Intake

Daily energy intake ranged from 9,056 to 14,682 kJ across participants (mean
11,245 kJ). Correlation analyses examined whether energy intake was associated
with changes in lean mass, strength, aerobic fitness, and body fat. High
individual variability in energy intake within each condition limits
group-level interpretation, but the regression plots provide a useful starting
point for exploring dose–response relationships between nutritional intake and
training adaptation.

# Why This Project
This project demonstrates end-to-end analytical skills that can be applied
to exercise and sports science domains: data cleaning, percentage change calculation, 
grouped summary statistics, bar chart visualisation, individual trajectory plots, and
Pearson correlation analyses. This workflow can be used directly by coaches and athlete
to benchmark training progress in a real-world setting and sport and exercise science
students who may have similar datasets to analyse. 

# Outputs
Figures (saved to outputs/figures/):

-Pre vs post bar charts for all outcome variables (figures 01–11)

-Percentage change bar charts by condition (figures 12–22)

-Overview panels — body composition and strength/fitness (figures 23–24)

-Individual subject trajectory plots — lean mass and leg press (figure 25)

-Correlation plots — energy intake, body composition, strength, aerobic
fitness, and baseline vs response (figures 26–30)

Tables (saved to outputs/tables/):

-summary_absolute.csv — mean ± SD for all pre and post variables by group

-summary_pct_change.csv — mean ± SD for all % change variables by group

# Limitations

This workflow is for wide datasets using Pre and Post measurements

No inferential statistics are included — analysis is descriptive only
