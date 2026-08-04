################################################################################
# 04_primary.R
# Primary logistic regression analysis (Table 2)
################################################################################

rm(list = ls())

library(tidyverse)

# Load data
data <- readRDS("data/imputed_dataset_1.rds")
imp_data <- readRDS("data/imp_data.rds")

################################################################################
# Helper functions
################################################################################

extract_or <- function(model, var = "ALP") {
  coef <- summary(model)$coefficients
  if (!var %in% rownames(coef)) {
    return(data.frame(OR = NA, CI_lower = NA, CI_upper = NA, p = NA))
  }
  est <- coef[var, "Estimate"]
  se <- coef[var, "Std. Error"]
  data.frame(OR = exp(est),
             CI_lower = exp(est - 1.96 * se),
             CI_upper = exp(est + 1.96 * se),
             p = coef[var, "Pr(>|z|)"])
}

################################################################################
# Define tertiles
################################################################################

tertile_bounds <- quantile(data$ALP, probs = c(0, 1/3, 2/3, 1), na.rm = TRUE)
data$ALP_tertile <- cut(data$ALP, breaks = tertile_bounds,
                        labels = c("T1", "T2", "T3"), include.lowest = TRUE)
data$ALP_tertile <- relevel(data$ALP_tertile, ref = "T1")

# Save tertile boundaries
write_csv(
  data.frame(Tertile = c("T1", "T2", "T3"),
             Range = c(
               paste0(round(tertile_bounds[1], 2), "-", round(tertile_bounds[2], 2)),
               paste0(round(tertile_bounds[2], 2), "-", round(tertile_bounds[3], 2)),
               paste0(round(tertile_bounds[3], 2), "-", round(tertile_bounds[4], 2))
             )),
  "output/tables/tertile_boundaries.csv"
)

################################################################################
# Define formulas
################################################################################

m1 <- as.formula("pd_subtype ~ ALP")
m2 <- as.formula("pd_subtype ~ ALP + age + sex + BMI + race")
m3 <- as.formula("pd_subtype ~ ALP + age + sex + BMI + race +
                  serum_glucose + serum_uric_acid + creatinine + AST")

t1 <- as.formula("pd_subtype ~ ALP_tertile")
t2 <- as.formula("pd_subtype ~ ALP_tertile + age + sex + BMI + race")
t3 <- as.formula("pd_subtype ~ ALP_tertile + age + sex + BMI + race +
                  serum_glucose + serum_uric_acid + creatinine + AST")

################################################################################
# Run models
################################################################################

# Continuous
m1_cont <- glm(m1, data = data, family = binomial)
m2_cont <- glm(m2, data = data, family = binomial)
m3_cont <- glm(m3, data = data, family = binomial)

# Tertile
m1_tert <- glm(t1, data = data, family = binomial)
m2_tert <- glm(t2, data = data, family = binomial)
m3_tert <- glm(t3, data = data, family = binomial)

# Extract results
cont <- rbind(
  data.frame(Model = "Model 1", Variable = "ALP (per 10 U/L)", extract_or(m1_cont)),
  data.frame(Model = "Model 2", Variable = "ALP (per 10 U/L)", extract_or(m2_cont)),
  data.frame(Model = "Model 3", Variable = "ALP (per 10 U/L)", extract_or(m3_cont))
)

t2_res <- rbind(
  data.frame(Model = "Model 1", Variable = "T2 vs T1", extract_or(m1_tert, "ALP_tertileT2")),
  data.frame(Model = "Model 2", Variable = "T2 vs T1", extract_or(m2_tert, "ALP_tertileT2")),
  data.frame(Model = "Model 3", Variable = "T2 vs T1", extract_or(m3_tert, "ALP_tertileT2"))
)

t3_res <- rbind(
  data.frame(Model = "Model 1", Variable = "T3 vs T1", extract_or(m1_tert, "ALP_tertileT3")),
  data.frame(Model = "Model 2", Variable = "T3 vs T1", extract_or(m2_tert, "ALP_tertileT3")),
  data.frame(Model = "Model 3", Variable = "T3 vs T1", extract_or(m3_tert, "ALP_tertileT3"))
)

results <- rbind(cont, t2_res, t3_res)
write_csv(results, "output/tables/primary_analysis_results.csv")

################################################################################
# Trend test
################################################################################

medians <- data %>% group_by(ALP_tertile) %>% summarise(median_ALP = median(ALP))
data$ALP_median <- case_when(
  data$ALP_tertile == "T1" ~ medians$median_ALP[1],
  data$ALP_tertile == "T2" ~ medians$median_ALP[2],
  data$ALP_tertile == "T3" ~ medians$median_ALP[3]
)

trend1 <- glm(pd_subtype ~ ALP_median, data = data, family = binomial)
trend2 <- glm(pd_subtype ~ ALP_median + age + sex + BMI + race, data = data, family = binomial)
trend3 <- glm(pd_subtype ~ ALP_median + age + sex + BMI + race +
                serum_glucose + serum_uric_acid + creatinine + AST,
              data = data, family = binomial)

trend_results <- data.frame(
  Model = c("Model 1", "Model 2", "Model 3"),
  Trend_p = c(
    summary(trend1)$coefficients["ALP_median", "Pr(>|z|)"],
    summary(trend2)$coefficients["ALP_median", "Pr(>|z|)"],
    summary(trend3)$coefficients["ALP_median", "Pr(>|z|)"]
  )
)
write_csv(trend_results, "output/tables/trend_test_results.csv")

cat("\nPrimary analysis complete. Table 2 prepared.\n")
