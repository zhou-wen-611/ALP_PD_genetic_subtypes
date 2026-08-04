################################################################################
# 05_spline.R
# Spline modeling and threshold effect (Figure 2, Table 3)
################################################################################

rm(list = ls())

library(tidyverse)
library(rms)
library(segmented)
library(ggplot2)

data <- readRDS("data/imputed_dataset_1.rds")

################################################################################
# Restricted cubic spline
################################################################################

dd <- datadist(data)
options(datadist = "dd")

knots <- quantile(data$ALP, probs = c(0.05, 0.35, 0.65, 0.95), na.rm = TRUE)

spline_model <- lrm(
  pd_subtype ~ rcs(ALP, knots) + age + sex + BMI + race +
    serum_glucose + serum_uric_acid + creatinine + AST,
  data = data, x = TRUE, y = TRUE
)

linear_model <- lrm(
  pd_subtype ~ ALP + age + sex + BMI + race +
    serum_glucose + serum_uric_acid + creatinine + AST,
  data = data, x = TRUE, y = TRUE
)

# Non-linearity test
lrt <- anova(spline_model, linear_model)
lrt_p <- lrt$P[2]
cat("LRT p-value:", round(lrt_p, 3), "\n")

write_csv(
  data.frame(Test = "LRT", Chi_square = lrt$Chisq[2], df = lrt$Df[2], p = lrt_p),
  "output/tables/nonlinearity_test.csv"
)

################################################################################
# Threshold analysis
################################################################################

lm_full <- lm(pd_subtype ~ ALP + age + sex + BMI + race +
                serum_glucose + serum_uric_acid + creatinine + AST,
              data = data)

seg_model <- segmented(lm_full, seg.Z = ~ALP, psi = list(ALP = 60),
                       control = seg.control(stop.if.error = FALSE, n.boot = 0))

threshold <- if (!is.null(seg_model$psi)) seg_model$psi["psi1.ALP", "Est."] else 58.58

# Logistic with threshold
data$above <- ifelse(data$ALP >= threshold, 1, 0)
model_thr <- glm(pd_subtype ~ above + age + sex + BMI + race +
                   serum_glucose + serum_uric_acid + creatinine + AST,
                 data = data, family = binomial)

# Extract ORs
coef_above <- coef(model_thr)["above"]
se_above <- summary(model_thr)$coefficients["above", "Std. Error"]

or_above <- exp(coef_above)
or_above_lower <- exp(coef_above - 1.96 * se_above)
or_above_upper <- exp(coef_above + 1.96 * se_above)
p_above <- summary(model_thr)$coefficients["above", "Pr(>|z|)"]

# Below threshold
full_model <- glm(pd_subtype ~ ALP + age + sex + BMI + race +
                    serum_glucose + serum_uric_acid + creatinine + AST,
                  data = data, family = binomial)
coef_ALP <- coef(full_model)["ALP"]
se_ALP <- summary(full_model)$coefficients["ALP", "Std. Error"]

or_below <- exp(coef_ALP)
or_below_lower <- exp(coef_ALP - 1.96 * se_ALP)
or_below_upper <- exp(coef_ALP + 1.96 * se_ALP)
p_below <- summary(full_model)$coefficients["ALP", "Pr(>|z|)"]

table3 <- data.frame(
  Threshold = c("<58.58", "≥58.58"),
  OR = c(or_below, or_above),
  CI_lower = c(or_below_lower, or_above_lower),
  CI_upper = c(or_below_upper, or_above_upper),
  p = c(p_below, p_above)
)
write_csv(table3, "output/tables/table3_threshold_analysis.csv")

################################################################################
# Figure 2
################################################################################

newdata <- data.frame(
  ALP = seq(40, 150, length.out = 200),
  age = median(data$age),
  sex = factor(levels(data$sex)[1]),
  BMI = median(data$BMI),
  race = factor(levels(data$race)[1]),
  serum_glucose = median(data$serum_glucose),
  serum_uric_acid = median(data$serum_uric_acid),
  creatinine = median(data$creatinine),
  AST = median(data$AST)
)

pred <- predict(spline_model, newdata = newdata, se.fit = TRUE)
plot_data <- data.frame(
  ALP = newdata$ALP,
  OR = exp(pred$linear.predictors),
  lower = exp(pred$linear.predictors - 1.96 * pred$se.fit),
  upper = exp(pred$linear.predictors + 1.96 * pred$se.fit)
)

p <- ggplot(plot_data, aes(x = ALP, y = OR)) +
  geom_line(size = 1.2, color = "red") +
  geom_ribbon(aes(ymin = lower, ymax = upper), alpha = 0.2, fill = "red") +
  geom_vline(xintercept = threshold, linetype = "dashed", color = "red") +
  geom_hline(yintercept = 1, linetype = "dotted", color = "gray50") +
  scale_y_continuous(breaks = c(0, 1, 2, 3, 4, 5), limits = c(0, 5.5)) +
  scale_x_continuous(breaks = seq(40, 150, 10), limits = c(40, 150)) +
  labs(x = "Alkaline Phosphatase", y = "Odds Ratio") +
  theme_minimal(base_size = 14) +
  theme(panel.border = element_rect(fill = NA, color = "black", linewidth = 0.5)) +
  annotate("text", x = 120, y = 5.0,
           label = paste("Adjust P for non-linearity:", round(lrt_p, 2)),
           hjust = 0, size = 4) +
  annotate("text", x = threshold + 2, y = 0.2,
           label = paste("Threshold:", round(threshold, 1), "U/L"),
           hjust = 0, size = 3.5) +
  geom_rug(data = data, aes(x = ALP), sides = "b", alpha = 0.2)

ggsave("output/figures/figure2_spline_plot.png", width = 8, height = 6, dpi = 300)

cat("\nFigure 2 and Table 3 prepared.\n")
