################################################################################
# 04_primary_analysis.R
# Primary logistic regression (continuous ALP) across all imputed datasets
################################################################################

rm(list = ls())

library(tidyverse)
library(mice)

# Load imputation object
imp_data <- readRDS("data/imp_data.rds")

################################################################################
# Function to run logistic regression on one dataset
################################################################################

run_logistic <- function(data, model_formula) {
  model <- glm(model_formula, data = data, family = binomial)
  return(model)
}

# Define models
# Model 1: Unadjusted
formula_m1 <- as.formula("pd_subtype ~ ALP")

# Model 2: Adjusted for age, sex, BMI, race
formula_m2 <- as.formula("pd_subtype ~ ALP + age + sex + BMI + race")

# Model 3: Fully adjusted
formula_m3 <- as.formula("pd_subtype ~ ALP + age + sex + BMI + race + 
                          serum_glucose + serum_uric_acid + creatinine + AST")

# Function to extract results
extract_or <- function(model) {
  coef_summary <- summary(model)$coefficients
  or <- exp(coef_summary["ALP", "Estimate"])
  ci_lower <- exp(coef_summary["ALP", "Estimate"] - 1.96 * coef_summary["ALP", "Std. Error"])
  ci_upper <- exp(coef_summary["ALP", "Estimate"] + 1.96 * coef_summary["ALP", "Std. Error"])
  p_value <- coef_summary["ALP", "Pr(>|t|)"]
  return(data.frame(OR = or, CI_lower = ci_lower, CI_upper = ci_upper, p = p_value))
}

################################################################################
# Run analysis on all 5 imputed datasets
################################################################################

results_all_models <- list()

for (i in 1:5) {
  data_i <- complete(imp_data, action = i)
  
  # Run all three models
  model1 <- run_logistic(data_i, formula_m1)
  model2 <- run_logistic(data_i, formula_m2)
  model3 <- run_logistic(data_i, formula_m3)
  
  # Extract results for ALP
  results_all_models[[i]] <- data.frame(
    imputation = i,
    model1 = extract_or(model1),
    model2 = extract_or(model2),
    model3 = extract_or(model3)
  )
}

# Combine results
results_df <- bind_rows(results_all_models, .id = "imputation")

# Display results
print(results_df)

# Save results
write_csv(results_df, "output/tables/primary_analysis_all_imputations.csv")

################################################################################
# VIF and model diagnostics
################################################################################

# Run final model on imputation 1
data_imp1 <- complete(imp_data, action = 1)
final_model <- run_logistic(data_imp1, formula_m3)

# VIF
library(car)
vif_values <- vif(final_model)
print(vif_values)

# Hosmer-Lemeshow test
library(ResourceSelection)
hl_test <- hoslem.test(final_model$y, fitted(final_model), g = 10)
print(hl_test)

# Save diagnostic results
diagnostics <- data.frame(
  variable = names(vif_values),
  vif = as.numeric(vif_values)
)
write_csv(diagnostics, "output/tables/model_diagnostics_vif.csv")
