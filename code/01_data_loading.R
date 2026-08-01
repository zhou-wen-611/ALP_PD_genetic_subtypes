################################################################################
# 01_data_loading.R
# Load PPMI data and prepare working environment
################################################################################

rm(list = ls())

# Load required packages
library(tidyverse)
library(haven)
library(readxl)

################################################################################
# Load PPMI data
################################################################################

# Replace this with your actual data loading code
ppmi_data <- read_csv("data/PPMI_data.csv")

# Check column names
names(ppmi_data)

# Select variables for analysis
# IMPORTANT: Adjust these column names to match your actual dataset
selected_vars <- ppmi_data %>%
  select(
    PATNO,                    # Participant ID
    pd_subtype,               # Genetic PD vs Sporadic PD
    ALP,                      # Alkaline Phosphatase (U/L)
    age,                      # Age at baseline (years)
    sex,                      # Sex (Male/Female)
    BMI,                      # Body Mass Index
    race,                     # Race/ethnicity
    serum_glucose,            # Serum Glucose (mmol/L)
    serum_uric_acid,          # Serum Uric Acid (umol/L)
    creatinine,               # Creatinine (umol/L)
    AST,                      # Aspartate Aminotransferase (U/L)
    ALT,                      # Alanine Aminotransferase (U/L)  # 新增！
    UPDRS3,                   # MDS-UPDRS Part III score
    disease_duration,         # Disease duration (years)
    HY_stage,                 # Hoehn & Yahr stage
    calcium,                  # Calcium (mmol/L)
    age_onset                 # Age of PD onset (years)  # 新增！Table 1中有
  )

# Check missing data
library(naniar)
miss_var_summary(selected_vars)

# Save the loaded data
saveRDS(selected_vars, file = "data/ppmi_data_loaded.rds")

cat("Data loading complete. Total participants:", nrow(selected_vars), "\n")
