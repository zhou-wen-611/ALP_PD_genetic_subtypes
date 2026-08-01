################################################################################
# 06_subgroup_analysis.R
# Subgroup analyses
################################################################################

rm(list = ls())

library(tidyverse)
library(forestplot)

# Load data
data <- readRDS("data/imputed_dataset_1.rds")

################################################################################
# Helper function to run subgroup analysis
################################################################################

run_subgroup_analysis <- function(data, formula, subgroup_var, subgroup_levels) {
  results <- list()
  
  for (level in subgroup_levels) {
    # Subset data
    subset_data <- data[data[[subgroup_var]] == level, ]
    
    # Skip if sample size too small
    if (nrow(subset_data) < 30) next
    
    # Run model
    model <- glm(formula, data = subset_data, family = binomial)
    
    # Extract ALP coefficient
    coef_summary <- summary(model)$coefficients
    if (!"ALP" %in% rownames(coef_summary)) next
    
    or <- exp(coef_summary["ALP", "Estimate"])
    ci_lower <- exp(coef_summary["ALP", "Estimate"] - 1.96 * coef_summary["ALP", "Std. Error"])
    ci_upper <- exp(coef_summary["ALP", "Estimate"] + 1.96 * coef_summary["ALP", "Std. Error"])
    p_value <- coef_summary["ALP", "Pr(>|t|)"]
    
    results[[as.character(level)]] <- data.frame(
      subgroup = paste(subgroup_var, level, sep = ": "),
      n = nrow(subset_data),
      OR = or,
      CI_lower = ci_lower,
      CI_upper = ci_upper,
      p = p_value
    )
  }
  
  return(bind_rows(results))
}

# Define full formula
full_formula <- as.formula("pd_subtype ~ ALP + age + sex + BMI + race + 
                            serum_glucose + serum_uric_acid + creatinine + AST")

################################################################################
# Run subgroup analyses
################################################################################

# Define subgroup variables and their levels
subgroups <- list(
  age = list(
    var = "age",
    levels = c("young", "old"),
    condition = function(x) ifelse(x < 60, "young", "old")
  ),
  sex = list(
    var = "sex",
    levels = levels(data$sex)
  ),
  BMI = list(
    var = "BMI",
    levels = c("normal", "overweight", "obese"),
    condition = function(x) cut(x, breaks = c(0, 25, 30, Inf), 
                                labels = c("normal", "overweight", "obese"))
  ),
  UPDRS3 = list(
    var = "UPDRS3",
    levels = c("low", "high"),
    condition = function(x) ifelse(x < median(x, na.rm = TRUE), "low", "high")
  ),
  disease_duration = list(
    var = "disease_duration",
    levels = c("short", "long"),
    condition = function(x) ifelse(x < median(x, na.rm = TRUE), "short", "long")
  ),
  HY_stage = list(
    var = "HY_stage",
    levels = c("early", "middle", "advanced"),
    condition = function(x) cut(x, breaks = c(0, 1.5, 2.5, 5), 
                                labels = c("early", "middle", "advanced"))
  )
)

# Create subgroup variables in data
data$age_group <- ifelse(data$age < 60, "young", "old")
data$BMI_group <- cut(data$BMI, breaks = c(0, 25, 30, Inf), 
                      labels = c("normal", "overweight", "obese"))
data$UPDRS3_group <- ifelse(data$UPDRS3 < median(data$UPDRS3, na.rm = TRUE), 
                            "low", "high")
data$duration_group <- ifelse(data$disease_duration < median(data$disease_duration, na.rm = TRUE), 
                              "short", "long")
data$HY_group <- cut(data$HY_stage, breaks = c(0, 1.5, 2.5, 5), 
                     labels = c("early", "middle", "advanced"))

# Run analysis for each subgroup
all_subgroup_results <- bind_rows(
  run_subgroup_analysis(data, full_formula, "sex", levels(data$sex)),
  run_subgroup_analysis(data, full_formula, "age_group", c("young", "old")),
  run_subgroup_analysis(data, full_formula, "BMI_group", c("normal", "overweight", "obese")),
  run_subgroup_analysis(data, full_formula, "UPDRS3_group", c("low", "high")),
  run_subgroup_analysis(data, full_formula, "duration_group", c("short", "long")),
  run_subgroup_analysis(data, full_formula, "HY_group", c("early", "middle", "advanced"))
)

print(all_subgroup_results)
write_csv(all_subgroup_results, "output/tables/subgroup_analysis_results.csv")
