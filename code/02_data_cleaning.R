################################################################################
# 02_data_cleaning.R
# Data preprocessing, variable selection, and multiple imputation
################################################################################

rm(list = ls())

library(tidyverse)
library(mice)
library(naniar)

# Load the data from previous step
ppmi_data <- readRDS("data/ppmi_data_loaded.rds")

################################################################################
# Select variables for analysis
################################################################################

# Adjust these column names to match your actual dataset
# This is an example based on typical PPMI variable names

selected_vars <- ppmi_data %>%
  select(
    # Participant ID
    PATNO,
    
    # Group assignment (genetic PD vs sporadic PD)
    # Adjust to your actual variable name
    pd_subtype,  # Should be factor: "Genetic" or "Sporadic"
    
    # Primary exposure
    ALP,         # Alkaline Phosphatase (U/L)
    
    # Covariates
    age,         # Age at baseline (years)
    sex,         # Sex (Male/Female)
    BMI,         # Body Mass Index
    race,        # Race/ethnicity
    
    # Biochemical markers
    serum_glucose,
    serum_uric_acid,
    creatinine,
    AST,
    
    # Clinical variables
    UPDRS3,      # MDS-UPDRS Part III score
    disease_duration,
    HY_stage,    # Hoehn & Yahr stage
    
    # Other variables
    calcium      # If available
  )

# Check missing data
miss_var_summary(selected_vars)

# Visualize missing data pattern
gg_miss_var(selected_vars)

# Save missing data summary for Supplementary Table 3
missing_summary <- miss_var_summary(selected_vars)
write_csv(missing_summary, "output/tables/supplementary_table3_missing.csv")

################################################################################
# Multiple Imputation by Chained Equations (MICE)
################################################################################

# Set seed for reproducibility
set.seed(2025)

# Define imputation method
# For continuous variables: predictive mean matching (pmm)
# For binary/factor variables: logistic regression (logreg)
init <- mice(selected_vars, maxit = 0)
meth <- init$method
meth[c("ALP", "age", "BMI", "serum_glucose", "serum_uric_acid", 
       "creatinine", "AST", "UPDRS3", "disease_duration", "HY_stage", 
       "calcium")] <- "pmm"
meth[c("sex", "race", "pd_subtype")] <- "logreg"

# Run multiple imputation
# Generate 5 imputed datasets with 50 iterations each
imp_data <- mice(
  selected_vars, 
  m = 5, 
  maxit = 50, 
  method = meth,
  seed = 2025,
  printFlag = TRUE
)

# Check convergence
plot(imp_data)

# Save the imputation object
saveRDS(imp_data, file = "data/imp_data.rds")

# Extract the first imputed dataset for primary analysis
imp1 <- complete(imp_data, action = 1)

# Check that all missing values are imputed
miss_var_summary(imp1)

# Save the completed datasets
for (i in 1:5) {
  complete_data <- complete(imp_data, action = i)
  write_csv(complete_data, paste0("data/imputed_dataset_", i, ".csv"))
}

# Save the first imputed dataset for subsequent analyses
saveRDS(imp1, file = "data/imputed_dataset_1.rds")

cat("Multiple imputation complete. 5 datasets generated.\n")
cat("First imputed dataset saved for primary analysis.\n")
