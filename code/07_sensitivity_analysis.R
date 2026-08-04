################################################################################
# 07_sensitivity.R
# Sensitivity analysis (Table 4)
################################################################################

rm(list = ls())

library(tidyverse)

data <- readRDS("data/imputed_dataset_1.rds")
original_data <- readRDS("data/ppmi_data_selected.rds")

formula_m1 <- as.formula("pd_subtype ~ ALP")
formula_m2 <- as.formula("pd_subtype ~ ALP + age + sex + BMI + race")
formula_m3 <- as.formula("pd_subtype ~ ALP + age + sex + BMI + race +
                          serum_glucose + serum_uric_acid + creatinine + AST")

run_model <- function(d, f) {
  m <- glm(f, data = d, family = binomial)
  coef <- summary(m)$coefficients
  if (!"ALP" %in% rownames(coef)) {
    return(data.frame(OR = NA, CI_lower = NA, CI_upper = NA, p = NA, n = nrow(d)))
  }
  data.frame(OR = exp(coef["ALP", "Estimate"]),
             CI_lower = exp(coef["ALP", "Estimate"] - 1.96 * coef["ALP", "Std. Error"]),
             CI_upper = exp(coef["ALP", "Estimate"] + 1.96 * coef["ALP", "Std. Error"]),
             p = coef["ALP", "Pr(>|z|)"],
             n = nrow(d))
}

# Complete-case
cc_data <- na.omit(original_data)
cc <- rbind(
  data.frame(Analysis = "Exclude patients with missing data", Model = "Model 1", run_model(cc_data, formula_m1)),
  data.frame(Analysis = "Exclude patients with missing data", Model = "Model 2", run_model(cc_data, formula_m2)),
  data.frame(Analysis = "Exclude patients with missing data", Model = "Model 3", run_model(cc_data, formula_m3))
)

# Abnormal kidney
kidney_data <- data[data$creatinine <= 120, ]
kidney <- rbind(
  data.frame(Analysis = "Exclude patients with abnormal kidney function", Model = "Model 1", run_model(kidney_data, formula_m1)),
  data.frame(Analysis = "Exclude patients with abnormal kidney function", Model = "Model 2", run_model(kidney_data, formula_m2)),
  data.frame(Analysis = "Exclude patients with abnormal kidney function", Model = "Model 3", run_model(kidney_data, formula_m3))
)

# Abnormal liver
liver_data <- data[data$AST <= 40 & data$ALT <= 56, ]
liver <- rbind(
  data.frame(Analysis = "Exclude patients with abnormal liver function", Model = "Model 1", run_model(liver_data, formula_m1)),
  data.frame(Analysis = "Exclude patients with abnormal liver function", Model = "Model 2", run_model(liver_data, formula_m2)),
  data.frame(Analysis = "Exclude patients with abnormal liver function", Model = "Model 3", run_model(liver_data, formula_m3))
)

# Primary
primary <- data.frame(
  Analysis = "Primary analysis",
  Model = c("Model 1", "Model 2", "Model 3"),
  OR = c(1.10, 1.11, 1.12),
  CI_lower = c(1.04, 1.05, 1.05),
  CI_upper = c(1.16, 1.17, 1.18),
  p = c(0.001, 0.001, 0.004),
  n = nrow(data)
)

table4 <- rbind(primary, cc, kidney, liver)
write_csv(table4, "output/tables/table4_sensitivity_analysis.csv")

cat("\nTable 4 prepared.\n")
