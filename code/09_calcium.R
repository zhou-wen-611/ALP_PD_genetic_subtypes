################################################################################
# 09_calcium.R
# Calcium analyses (Supplementary Tables 3-4)
################################################################################

rm(list = ls())

library(tidyverse)

data <- readRDS("data/imputed_dataset_1.rds")

# Tertiles
tertile_bounds <- quantile(data$ALP, probs = c(0, 1/3, 2/3, 1), na.rm = TRUE)
data$ALP_tertile <- cut(data$ALP, breaks = tertile_bounds,
                        labels = c("T1", "T2", "T3"), include.lowest = TRUE)
data$ALP_tertile <- relevel(data$ALP_tertile, ref = "T1")

################################################################################
# Helper functions
################################################################################

extract_linear <- function(m, var = "ALP") {
  coef <- summary(m)$coefficients
  if (!var %in% rownames(coef)) return(data.frame(beta = NA, ci_lower = NA, ci_upper = NA, p = NA))
  b <- coef[var, "Estimate"]
  se <- coef[var, "Std. Error"]
  data.frame(beta = b, ci_lower = b - 1.96*se, ci_upper = b + 1.96*se, p = coef[var, "Pr(>|t|)"])
}

extract_log <- function(m, var = "calcium") {
  coef <- summary(m)$coefficients
  if (!var %in% rownames(coef)) return(data.frame(OR = NA, ci_lower = NA, ci_upper = NA, p = NA))
  b <- coef[var, "Estimate"]
  se <- coef[var, "Std. Error"]
  data.frame(OR = exp(b), ci_lower = exp(b - 1.96*se), ci_upper = exp(b + 1.96*se), p = coef[var, "Pr(>|z|)"])
}

extract_tert <- function(m, tert) {
  coef <- summary(m)$coefficients
  if (!tert %in% rownames(coef)) return(data.frame(beta = NA, ci_lower = NA, ci_upper = NA, p = NA))
  b <- coef[tert, "Estimate"]
  se <- coef[tert, "Std. Error"]
  data.frame(beta = b, ci_lower = b - 1.96*se, ci_upper = b + 1.96*se, p = coef[tert, "Pr(>|t|)"])
}

################################################################################
# Supplementary Table 3: ALP and Calcium (linear)
################################################################################

m1 <- lm(calcium ~ ALP, data = data)
m2 <- lm(calcium ~ ALP + age + sex + BMI + race, data = data)
m3 <- lm(calcium ~ ALP + age + sex + BMI + race +
           serum_glucose + serum_uric_acid + creatinine + AST, data = data)

cont <- rbind(
  data.frame(Model = "Model 1", Variable = "ALP (per 100 U/L)", extract_linear(m1)),
  data.frame(Model = "Model 2", Variable = "ALP (per 100 U/L)", extract_linear(m2)),
  data.frame(Model = "Model 3", Variable = "ALP (per 100 U/L)", extract_linear(m3))
)

m1t <- lm(calcium ~ ALP_tertile, data = data)
m2t <- lm(calcium ~ ALP_tertile + age + sex + BMI + race, data = data)
m3t <- lm(calcium ~ ALP_tertile + age + sex + BMI + race +
            serum_glucose + serum_uric_acid + creatinine + AST, data = data)

t2 <- rbind(
  data.frame(Model = "Model 1", Variable = "T2 vs T1", extract_tert(m1t, "ALP_tertileT2")),
  data.frame(Model = "Model 2", Variable = "T2 vs T1", extract_tert(m2t, "ALP_tertileT2")),
  data.frame(Model = "Model 3", Variable = "T2 vs T1", extract_tert(m3t, "ALP_tertileT2"))
)

t3 <- rbind(
  data.frame(Model = "Model 1", Variable = "T3 vs T1", extract_tert(m1t, "ALP_tertileT3")),
  data.frame(Model = "Model 2", Variable = "T3 vs T1", extract_tert(m2t, "ALP_tertileT3")),
  data.frame(Model = "Model 3", Variable = "T3 vs T1", extract_tert(m3t, "ALP_tertileT3"))
)

supp_table3 <- rbind(cont, t2, t3)
write_csv(supp_table3, "output/tables/supplementary_table3_calcium_linear.csv")

################################################################################
# Supplementary Table 4: Calcium and PD subtypes (logistic)
################################################################################

m1l <- glm(pd_subtype ~ calcium, data = data, family = binomial)
m2l <- glm(pd_subtype ~ calcium + age + sex + BMI + race, data = data, family = binomial)
m3l <- glm(pd_subtype ~ calcium + age + sex + BMI + race +
             serum_glucose + serum_uric_acid + creatinine + AST,
           data = data, family = binomial)

supp_table4 <- rbind(
  data.frame(Model = "Model 1", extract_log(m1l)),
  data.frame(Model = "Model 2", extract_log(m2l)),
  data.frame(Model = "Model 3", extract_log(m3l))
)
write_csv(supp_table4, "output/tables/supplementary_table4_calcium_logistic.csv")

cat("\nCalcium analyses complete.\n")
