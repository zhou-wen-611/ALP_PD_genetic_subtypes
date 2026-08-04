################################################################################
# 01_data_prep.R
# Data loading and preprocessing
#
# USERS: Place your PPMI data file in the data/ folder and update the file path
# and variable names below.
################################################################################

rm(list = ls())

# Load required packages
library(tidyverse)
library(haven)
library(readxl)
library(naniar)

################################################################################
# IMPORTANT: USER MUST UPDATE THIS SECTION
################################################################################

# Specify your data file path and format
# Uncomment ONE of the following options:

# Option 1: SPSS format (.sav)
# ppmi_data <- read_sav("data/your_data_file.sav")

# Option 2: CSV format (.csv)
# ppmi_data <- read_csv("data/your_data_file.csv")

# Option 3: Excel format (.xlsx)
# ppmi_data <- read_excel("data/your_data_file.xlsx")

# If using multiple PPMI files, merge them here
# Example:
# demo <- read_csv("data/PPMI_demographics.csv")
# clin <- read_csv("data/PPMI_clinical.csv")
# gen <- read_csv("data/PPMI_genetic.csv")
# ppmi_data <- demo %>%
#   left_join(clin, by = "PATNO") %>%
#   left_join(gen, by = "PATNO")

# Stop if data not loaded
if (!exists("ppmi_data")) {
  stop("Please update the file path in 01_data_prep.R (see 'IMPORTANT' section).")
}

################################################################################
# Data inspection
################################################################################

cat("Data loaded. Total participants:", nrow(ppmi_data), "\n")
cat("Number of variables:", ncol(ppmi_data), "\n")
cat("\nColumn names:\n")
print(names(ppmi_data))

################################################################################
# IMPORTANT: USER MUST UPDATE VARIABLE NAMES BELOW
################################################################################

# Select and rename variables for analysis
# Modify the column names to match your actual PPMI data

selected_vars <- ppmi_data %>%
  select(
    PATNO,                     # Participant ID
    pd_subtype,                # Genetic vs Sporadic PD
    ALP,                       # Alkaline Phosphatase (U/L)
    age,                       # Age at baseline
    sex,                       # Sex
    BMI,                       # Body Mass Index
    race,                      # Race/ethnicity
    serum_glucose,             # Serum Glucose (mmol/L)
    serum_uric_acid,           # Serum Uric Acid (umol/L)
    creatinine,                # Creatinine (umol/L)
    AST,                       # Aspartate Aminotransferase (U/L)
    ALT,                       # Alanine Aminotransferase (U/L)
    calcium,                   # Calcium (mmol/L)
    UPDRS3,                    # MDS-UPDRS Part III score
    disease_duration,          # Disease duration (years)
    HY_stage,                  # Hoehn & Yahr stage
    age_onset                  # Age of PD onset
  )

# Check selected data
cat("\nSelected variables:\n")
print(names(selected_vars))

# Check missing data
cat("\nMissing data summary:\n")
miss_summary <- miss_var_summary(selected_vars)
print(miss_summary)

# Save selected data
saveRDS(selected_vars, file = "data/ppmi_data_selected.rds")
write_csv(miss_summary, "output/tables/missing_data_summary.csv")

cat("\nData preparation complete. Saved to data/ppmi_data_selected.rds\n")
