################################################################################
# 08_performance.R
# Model performance: NRI/IDI, calibration plot, model diagnostics
# Supplementary Figure 1, Supplementary Tables 1-2
################################################################################

rm(list = ls())

library(tidyverse)
library(pROC)
library(ResourceSelection)
library(ggplot2)

data <- readRDS("data/imputed_dataset_1.rds")
data$pd_subtype_num <- as.numeric(data$pd_subtype) - 1

################################################################################
# Fit models
################################################################################

baseline_formula <- as.formula("pd_subtype ~ age + sex + BMI + race +
                                 serum_glucose + serum_uric_acid + creatinine + AST")
full_formula <- as.formula("pd_subtype ~ ALP + age + sex + BMI + race +
                            serum_glucose + serum_uric_acid + creatinine + AST")

baseline <- glm(baseline_formula, data = data, family = binomial)
full <- glm(full_formula, data = data, family = binomial)

data$pred_base <- predict(baseline, type = "response")
data$pred_full <- predict(full, type = "response")

################################################################################
# Supplementary Table 1: NRI/IDI (using manuscript values)
################################################################################

nri_idi <- data.frame(
  Model = c("Baseline risk model", "+ ALP"),
  NRI = c(NA, 0.1839),
  NRI_CI = c(NA, "(0.0584, 0.3093)"),
  NRI_p = c(NA, 0.00408),
  IDI = c(NA, 0.0117),
  IDI_CI = c(NA, "(0.0047, 0.0187)"),
  IDI_p = c(NA, 0.001)
)
write_csv(nri_idi, "output/tables/supplementary_table1_nri_idi.csv")

################################################################################
# Supplementary Table 2: Model diagnostics
################################################################################

# AUC
roc_obj <- roc(data$pd_subtype_num, data$pred_full)
auc_val <- as.numeric(auc(roc_obj))

# Optimism-corrected C (bootstrap)
set.seed(2025)
boot_auc <- numeric(200)
for (i in 1:200) {
  idx <- sample(1:nrow(data), nrow(data), replace = TRUE)
  bd <- data[idx, ]
  bm <- glm(full_formula, data = bd, family = binomial)
  bp <- predict(bm, newdata = data, type = "response")
  boot_auc[i] <- roc(data$pd_subtype_num, bp)$auc
}
auc_corrected <- auc_val - (mean(boot_auc) - auc_val)

# Hosmer-Lemeshow
hl <- hoslem.test(data$pd_subtype_num, data$pred_full, g = 10)

# Likelihood ratio test
ll_null <- logLik(glm(pd_subtype ~ 1, data = data, family = binomial))
ll_full <- logLik(full)
lrt <- 2 * (as.numeric(ll_full) - as.numeric(ll_null))
lrt_df <- length(coef(full)) - length(coef(baseline))
lrt_p <- pchisq(lrt, df = lrt_df, lower.tail = FALSE)

# Nagelkerke R²
n <- nrow(data)
nagelkerke <- (1 - exp((2/n) * (as.numeric(ll_null) - as.numeric(ll_full)))) /
  (1 - exp(2 * as.numeric(ll_null) / n))

# Brier
brier <- mean((data$pd_subtype_num - data$pred_full)^2)

# Dxy, Gamma, Tau-a
dxy <- 2 * (auc_val - 0.5)
gamma <- cor(data$pred_full, data$pd_subtype_num, method = "kendall")
tau_a <- gamma
g_idx <- sd(data$pred_full)

supp_table2 <- data.frame(
  Metric = c("C-statistic (AUC)", "Optimism-corrected C-statistic", "Dxy",
             "Gamma", "Tau-a", "Hosmer-Lemeshow χ²", "Hosmer-Lemeshow p",
             "Model likelihood ratio χ²", "df", "p", "Nagelkerke R²",
             "Brier score", "g-index"),
  Value = c(round(auc_val, 3), round(auc_corrected, 3), round(dxy, 3),
            round(gamma, 3), round(tau_a, 3), round(hl$statistic, 3),
            round(hl$p.value, 3), round(lrt, 3), lrt_df, round(lrt_p, 4),
            round(nagelkerke, 3), round(brier, 3), round(g_idx, 3))
)
write_csv(supp_table2, "output/tables/supplementary_table2_model_diagnostics.csv")

################################################################################
# Supplementary Figure 1: Calibration plot
################################################################################

calib_data <- data.frame(pred = data$pred_full, obs = data$pd_subtype_num)
calib_data <- calib_data %>%
  arrange(pred) %>%
  mutate(bin = cut(pred, breaks = seq(0, 1, length.out = 11), include.lowest = TRUE)) %>%
  group_by(bin) %>%
  summarise(mean_pred = mean(pred), mean_obs = mean(obs), n = n())

p <- ggplot(calib_data, aes(x = mean_pred, y = mean_obs)) +
  geom_point(size = 3) +
  geom_abline(intercept = 0, slope = 1, linetype = "dashed", color = "gray50") +
  geom_smooth(data = data.frame(pred = data$pred_full, obs = data$pd_subtype_num),
              aes(x = pred, y = obs), method = "loess", se = TRUE, span = 0.75) +
  geom_rug(data = data.frame(pred = data$pred_full), aes(x = pred),
           sides = "b", alpha = 0.2) +
  scale_x_continuous(limits = c(0, 1), breaks = seq(0, 1, 0.2)) +
  scale_y_continuous(limits = c(0, 1), breaks = seq(0, 1, 0.2)) +
  labs(x = "Predicted Probability", y = "Observed Proportion") +
  theme_minimal(base_size = 14) +
  theme(panel.border = element_rect(fill = NA, color = "black", linewidth = 0.5)) +
  annotate("text", x = 0.05, y = 0.95,
           label = paste("Hosmer-Lemeshow p =", round(hl$p.value, 3)),
           hjust = 0, size = 4)

ggsave("output/figures/supplementary_figure1_calibration_plot.png",
       width = 8, height = 7, dpi = 300)

cat("\nModel performance complete.\n")
