################################################################################
# 01_data_loading.R
# Load PPMI data and prepare working environment
################################################################################

# Clear environment
rm(list = ls())

# Set working directory (adjust to your local path)
# setwd("/path/to/ALP_PD_genetic_subtypes")

# Load required packages
library(tidyverse)
library(haven)   # for reading .sav or .dta files
library(readxl)  # for reading .xlsx files

################################################################################
# Load PPMI data
################################################################################

# NOTE: Update these paths to point to your actual PPMI data files
# PPMI data is typically provided in multiple files.
# Below is an example structure - adjust according to your actual data.

# Load participant demographics and clinical data
# Example: Assuming you have a combined dataset file
# If the data is in SPSS format (.sav):
# ppmi_data <- read_sav("data/PPMI_baseline_data.sav")

# If the data is in CSV format:
# ppmi_data <- read_csv("data/PPMI_baseline_data.csv")

# If the data is in Excel format:
# ppmi_data <- read_excel("data/PPMI_baseline_data.xlsx")

# For this template, we create a placeholder
# Replace this with your actual data loading code
ppmi_data <- read_csv("data/PPMI_data.csv")

# View data structure
str(ppmi_data)
glimpse(ppmi_data)

# Check column names
names(ppmi_data)

# Save the loaded data for subsequent scripts
saveRDS(ppmi_data, file = "data/ppmi_data_loaded.rds")

cat("Data loading complete. Total participants:", nrow(ppmi_data), "\n")
