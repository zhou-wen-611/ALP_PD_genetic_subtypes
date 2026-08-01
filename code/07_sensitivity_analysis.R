################################################################################
# 07_sensitivity_analysis.R
# Sensitivity analyses: complete-case, liver function, kidney function
################################################################################

rm(list = ls())

library(tidyverse)

# Load data
data <- readRDS("data/imputed_dataset_1.rds")

# Define full formula
full_formula <- as.formula("pd_subtype ~ ALP + age + sex + BMI + race + 
                            serum_glucose + serum_uric_acid + creatinine + AST")

################################################################################
# Helper function: run model and extract OR for ALP
################################################################################

run_model_extract_alp <- function(data, formula) {
  model <- glm(formula, data = data, family = binomial)
  coef_summary <- summary(model)$coefficients
  if (!"ALP" %in% rownames(coef_summary)) return(NULL)
  
  data.frame(
    OR = exp(coef_summary["ALP", "Estimate"]),
    CI_lower = exp(coef_summary["ALP", "Estimate"] - 1.96 * coef_summary["ALP", "Std. Error"]),
    CI_upper = exp(coef_summary["ALP", "Estimate"] + 1.96 * coef_summary["ALP", "Std. Error"]),
    p = coef_summary["ALP", "Pr(>|t|)"],
    n = nrow(data)
  )
}

################################################################################
# 1. Complete-case analysis
################################################################################

# Remove rows with any missing values
complete_data <- na.omit(data)
cc_result <- run_model_extract_alp(complete_data, full_formula)
cc_result$analysis <- "Complete-case"

################################################################################
# 2. Exclude participants with abnormal liver function
################################################################################

# Assuming AST > 40 U/L is considered abnormal (adjust based on your lab)
# Note: You need the original AST values before imputation for this analysis
# For demonstration, using the imputed dataset
normal_liver <- data[data$AST <= 40, ]  # Adjust threshold
liver_result <- run_model_extract_alp(normal_liver, full_formula)
liver_result$analysis <- "Exclude abnormal liver function"

################################################################################
# 3. Exclude participants with abnormal kidney function
################################################################################

# Assuming creatinine > 1.2 mg/dL is considered abnormal (adjust based on your lab)
normal_kidney <- data[data$creatinine <= 1.2, ]  # Adjust threshold
kidney_result <- run_model_extract_alp(normal_kidney, full_formula)
kidney_result$analysis <- "Exclude abnormal kidney function"

################################################################################
# Combine sensitivity results
################################################################################

# Get primary result
primary_result <- run_model_extract_alp(data, full_formula)
primary_result$analysis <- "Primary (imputed data)"

sensitivity_results <- bind_rows(primary_result, cc_result, liver_result, kidney_result)
sensitivity_results <- sensitivity_results %>%
  select(analysis, n, OR, CI_lower, CI_upper, p)

print(sensitivity_results)
write_csv(sensitivity_results, "output/tables/sensitivity_analysis_results.csv")
