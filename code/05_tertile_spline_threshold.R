################################################################################
# 05_tertile_spline_threshold.R
# Tertile analysis, restricted cubic spline, and threshold effect
################################################################################

rm(list = ls())

library(tidyverse)
library(rms)
library(segmented)

# Load imputation 1 dataset
data <- readRDS("data/imputed_dataset_1.rds")

################################################################################
# Create tertile groups
################################################################################

data$ALP_tertile <- cut(data$ALP, 
                        breaks = quantile(data$ALP, probs = c(0, 1/3, 2/3, 1), 
                                          na.rm = TRUE),
                        labels = c("T1", "T2", "T3"),
                        include.lowest = TRUE)

# Check tertile boundaries
tertile_summary <- data %>%
  group_by(ALP_tertile) %>%
  summarise(
    n = n(),
    min_ALP = min(ALP, na.rm = TRUE),
    max_ALP = max(ALP, na.rm = TRUE),
    mean_ALP = mean(ALP, na.rm = TRUE)
  )
print(tertile_summary)

################################################################################
# Logistic regression with tertiles
################################################################################

# Model 1: Unadjusted
m1_tertile <- glm(pd_subtype ~ ALP_tertile, data = data, family = binomial)

# Model 2: Adjusted for age, sex, BMI, race
m2_tertile <- glm(pd_subtype ~ ALP_tertile + age + sex + BMI + race, 
                  data = data, family = binomial)

# Model 3: Fully adjusted
m3_tertile <- glm(pd_subtype ~ ALP_tertile + age + sex + BMI + race + 
                   serum_glucose + serum_uric_acid + creatinine + AST, 
                 data = data, family = binomial)

# Extract ORs
extract_tertile_or <- function(model) {
  coef_summary <- summary(model)$coefficients
  or_df <- data.frame(
    tertile = rownames(coef_summary)[-1],
    OR = exp(coef_summary[-1, "Estimate"]),
    CI_lower = exp(coef_summary[-1, "Estimate"] - 1.96 * coef_summary[-1, "Std. Error"]),
    CI_upper = exp(coef_summary[-1, "Estimate"] + 1.96 * coef_summary[-1, "Std. Error"]),
    p = coef_summary[-1, "Pr(>|t|)"]
  )
  return(or_df)
}

# Combine tertile results
tertile_results <- data.frame(
  model = c(rep("Model 1", 2), rep("Model 2", 2), rep("Model 3", 2)),
  rbind(extract_tertile_or(m1_tertile),
        extract_tertile_or(m2_tertile),
        extract_tertile_or(m3_tertile))
)
print(tertile_results)

write_csv(tertile_results, "output/tables/tertile_analysis_results.csv")

################################################################################
# Trend test
################################################################################

# Assign median values to each tertile
tertile_medians <- data %>%
  group_by(ALP_tertile) %>%
  summarise(median_ALP = median(ALP, na.rm = TRUE))

data$ALP_median <- ifelse(data$ALP_tertile == "T1", tertile_medians$median_ALP[1],
                         ifelse(data$ALP_tertile == "T2", tertile_medians$median_ALP[2],
                                tertile_medians$median_ALP[3]))

# Trend test using median values as continuous
trend_model <- glm(pd_subtype ~ ALP_median + age + sex + BMI + race + 
                    serum_glucose + serum_uric_acid + creatinine + AST,
                  data = data, family = binomial)
trend_p <- summary(trend_model)$coefficients["ALP_median", "Pr(>|t|)"]
cat("Trend test p-value:", trend_p, "\n")

################################################################################
# Restricted Cubic Spline
################################################################################

# Set datadist for rms
dd <- datadist(data)
options(datadist = "dd")

# RCS with 4 knots at 5th, 35th, 65th, 95th percentiles
knots <- quantile(data$ALP, probs = c(0.05, 0.35, 0.65, 0.95), na.rm = TRUE)

# Fit spline model
spline_model <- lrm(pd_subtype ~ rcs(ALP, knots) + age + sex + BMI + race +
                      serum_glucose + serum_uric_acid + creatinine + AST,
                    data = data, x = TRUE, y = TRUE)

# Test for non-linearity (likelihood ratio test)
# Compare with linear model
linear_model <- lrm(pd_subtype ~ ALP + age + sex + BMI + race +
                     serum_glucose + serum_uric_acid + creatinine + AST,
                   data = data, x = TRUE, y = TRUE)

# LRT for non-linearity
lrt_p <- anova(spline_model, linear_model)$P[2]
cat("LRT for non-linearity p-value:", lrt_p, "\n")

################################################################################
# Threshold effect (two-segment linear regression)
################################################################################

# Prepare data for segmented model
# We need to use a linear model first, then apply segmented
lm_model <- lm(pd_subtype ~ ALP + age + sex + BMI + race +
                serum_glucose + serum_uric_acid + creatinine + AST,
              data = data)

# Use segmented to find threshold
seg_model <- segmented(lm_model, seg.Z = ~ALP, 
                       psi = list(ALP = 60),  # Initial guess around threshold
                       control = seg.control(stop.if.error = FALSE, n.boot = 0))

# Extract threshold
threshold <- seg_model$psi["psi1.ALP", "Est."]
threshold_ci_low <- seg_model$psi["psi1.ALP", "CI."][1]
threshold_ci_high <- seg_model$psi["psi1.ALP", "CI."][2]

cat("Threshold estimate:", threshold, "\n")
cat("95% CI:", threshold_ci_low, "-", threshold_ci_high, "\n")

# Save threshold results
threshold_results <- data.frame(
  threshold = threshold,
  ci_lower = threshold_ci_low,
  ci_upper = threshold_ci_high
)
write_csv(threshold_results, "output/tables/threshold_analysis_results.csv")

################################################################################
# Generate spline plot (Figure)
################################################################################

library(ggplot2)

# Predict from spline model
# Create a sequence of ALP values for prediction
newdata <- data.frame(
  ALP = seq(min(data$ALP), max(data$ALP), length.out = 100),
  age = median(data$age),
  sex = factor(levels(data$sex)[1]),
  BMI = median(data$BMI),
  race = factor(levels(data$race)[1]),
  serum_glucose = median(data$serum_glucose),
  serum_uric_acid = median(data$serum_uric_acid),
  creatinine = median(data$creatinine),
  AST = median(data$AST)
)

# Predict using the model
pred <- predict(spline_model, newdata = newdata, se.fit = TRUE)

# Create plot data
plot_data <- data.frame(
  ALP = newdata$ALP,
  log_odds = pred$linear.predictors,
  lower = pred$linear.predictors - 1.96 * pred$se.fit,
  upper = pred$linear.predictors + 1.96 * pred$se.fit
)

# Plot
p <- ggplot(plot_data, aes(x = ALP, y = log_odds)) +
  geom_line(size = 1.2) +
  geom_ribbon(aes(ymin = lower, ymax = upper), alpha = 0.3) +
  geom_vline(xintercept = threshold, linetype = "dashed", color = "red") +
  labs(
    x = "ALP (U/L)",
    y = "Log-odds of Genetic PD",
    title = "Restricted Cubic Spline: ALP vs Genetic PD Status"
  ) +
  theme_minimal(base_size = 14)

ggsave("output/figures/spline_plot.png", plot = p, width = 8, height = 6, dpi = 300)
ggsave("output/figures/spline_plot.pdf", plot = p, width = 8, height = 6)

cat("Spline plot saved.\n")
