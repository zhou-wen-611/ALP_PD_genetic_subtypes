################################################################################
# 01_data_loading.R
# Data loading and initial processing for ALP and PD Genetic Subtypes study
#
# This script loads the PPMI dataset and prepares the working environment.
# All variable names should be adjusted to match the actual PPMI data.
################################################################################

# Clear environment
rm(list = ls())

# Load required packages
library(tidyverse)
library(haven)
library(readxl)

# Set working directory (adjust to your local path)
# setwd("/path/to/ALP_PD_genetic_subtypes")

################################################################################
# Load PPMI data
################################################################################

# IMPORTANT: Update these paths to point to your actual PPMI data files
# The PPMI data is typically provided in multiple files.
# Below is an example structure - adjust according to your actual data.

# Option 1: If data is in SPSS format (.sav)
# ppmi_data <- read_sav("data/PPMI_baseline_data.sav")

# Option 2: If data is in CSV format
# ppmi_data <- read_csv("data/PPMI_baseline_data.csv")

# Option 3: If data is in Excel format
# ppmi_data <- read_excel("data/PPMI_baseline_data.xlsx")

# For this template, we use CSV as an example
# Replace this with your actual data loading code
ppmi_data <- read_csv("data/PPMI_data.csv")

# View data structure
cat("Data loaded successfully.\n")
cat("Total participants:", nrow(ppmi_data), "\n")
cat("Number of variables:", ncol(ppmi_data), "\n")

# Check column names to identify variable names
cat("\nColumn names in the dataset:\n")
print(names(ppmi_data))

# View first few rows
glimpse(ppmi_data)

# Check for duplicate participant IDs
if ("PATNO" %in% names(ppmi_data)) {
  cat("\nChecking for duplicate PATNO...\n")
  dup_count <- sum(duplicated(ppmi_data$PATNO))
  cat("Duplicate PATNO entries:", dup_count, "\n")
}

################################################################################
# Select variables for analysis
################################################################################

# IMPORTANT: Adjust these column names to match your actual dataset
# These are typical PPMI variable names - modify as needed

# Define the variables to select
selected_vars <- ppmi_data %>%
  select(
    # Participant identifier
    PATNO,
    
    # PD subtype classification (Genetic vs Sporadic)
    # This should be a factor variable
    pd_subtype,
    
    # Primary exposure variable
    ALP,                      # Alkaline Phosphatase (U/L)
    
    # Demographic variables
    age,                      # Age at baseline (years)
    sex,                      # Sex (Male/Female)
    BMI,                      # Body Mass Index (kg/m^2)
    race,                     # Race/ethnicity
    
    # Biochemical markers
    serum_glucose,            # Serum Glucose (mmol/L)
    serum_uric_acid,          # Serum Uric Acid (umol/L)
    creatinine,               # Creatinine (umol/L)
    AST,                      # Aspartate Aminotransferase (U/L)
    ALT,                      # Alanine Aminotransferase (U/L)
    calcium,                  # Calcium (mmol/L)
    
    # Clinical variables
    UPDRS3,                   # MDS-UPDRS Part III score
    disease_duration,         # Disease duration (years)
    HY_stage,                 # Hoehn & Yahr stage
    age_onset                 # Age of PD onset (years)
  )

# Check the structure of selected data
cat("\nSelected data structure:\n")
str(selected_vars)

# Check for missing data summary
cat("\nMissing data summary:\n")
library(naniar)
miss_summary <- miss_var_summary(selected_vars)
print(miss_summary)

# Save the loaded data for subsequent scripts
saveRDS(selected_vars, file = "data/ppmi_data_loaded.rds")
write_csv(miss_summary, "output/tables/missing_data_summary.csv")

cat("\nData loading complete. File saved to data/ppmi_data_loaded.rds\n")
cat("Total participants:", nrow(selected_vars), "\n")
