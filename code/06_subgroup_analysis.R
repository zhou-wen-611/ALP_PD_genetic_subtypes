################################################################################
# 06_subgroup.R
# Subgroup analysis (Figure 3)
################################################################################

rm(list = ls())

library(tidyverse)
library(ggplot2)

data <- readRDS("data/imputed_dataset_1.rds")

################################################################################
# Create subgroup variables
################################################################################

data$age_group <- ifelse(data$age < 65, "<65", "≥65")
data$BMI_group <- cut(data$BMI, breaks = c(0, 25, 30, Inf),
                      labels = c("<25", "25-30", "≥30"))
data$UPDRS3_group <- ifelse(data$UPDRS3 < 33, "<33", "≥33")
data$HY_group <- ifelse(as.numeric(data$HY_stage) < 2, "<II", "≥II")
data$duration_group <- ifelse(data$disease_duration < 2, "<2", "≥2")

subgroup_vars <- list(
  list(var = "age_group", label = "Age (years)"),
  list(var = "sex", label = "Sex"),
  list(var = "BMI_group", label = "BMI (kg/m²)"),
  list(var = "UPDRS3_group", label = "UPDRS 3 score"),
  list(var = "HY_group", label = "Hoehn & Yahr stage"),
  list(var = "duration_group", label = "Disease duration (years)")
)

formula_full <- as.formula("pd_subtype ~ ALP + age + sex + BMI + race +
                            serum_glucose + serum_uric_acid + creatinine + AST")

################################################################################
# Run subgroup analyses
################################################################################

run_subgroup <- function(data, formula, var, label) {
  levels <- unique(data[[var]])
  results <- list()
  for (level in levels) {
    sub <- data[data[[var]] == level, ]
    if (nrow(sub) < 30) next
    m <- glm(formula, data = sub, family = binomial)
    coef <- summary(m)$coefficients
    if (!"ALP" %in% rownames(coef)) next
    results[[as.character(level)]] <- data.frame(
      subgroup = label, level = as.character(level),
      n = nrow(sub), events = sum(sub$pd_subtype == "Genetic"),
      OR = exp(coef["ALP", "Estimate"]),
      CI_lower = exp(coef["ALP", "Estimate"] - 1.96 * coef["ALP", "Std. Error"]),
      CI_upper = exp(coef["ALP", "Estimate"] + 1.96 * coef["ALP", "Std. Error"]),
      p = coef["ALP", "Pr(>|z|)"]
    )
  }
  bind_rows(results)
}

calc_interaction <- function(data, formula, var) {
  f <- update(formula, as.formula(paste(". ~ . +", var, "+ ALP:", var)))
  m <- glm(f, data = data, family = binomial)
  coef <- summary(m)$coefficients
  terms <- rownames(coef)
  matched <- terms[grepl(paste0("ALP:", var), terms)]
  if (length(matched) > 0) return(coef[matched[1], "Pr(>|z|)"])
  return(NA)
}

all_results <- list()
int_p <- list()

for (sv in subgroup_vars) {
  var <- sv$var
  all_results[[var]] <- run_subgroup(data, formula_full, var, sv$label)
  int_p[[var]] <- calc_interaction(data, formula_full, var)
}

subgroup_results <- bind_rows(all_results)
subgroup_results$interaction_p <- unlist(int_p)[subgroup_results$subgroup]

write_csv(subgroup_results, "output/tables/subgroup_analysis_results.csv")

################################################################################
# Figure 3: Forest plot
################################################################################

plot_data <- subgroup_results %>%
  mutate(label = paste0(subgroup, ": ", level),
         label = factor(label, levels = rev(label)))

p <- ggplot(plot_data, aes(x = OR, y = label)) +
  geom_vline(xintercept = 1, linetype = "dashed", color = "gray50") +
  geom_errorbarh(aes(xmin = CI_lower, xmax = CI_upper),
                 height = 0.2, color = "blue", size = 0.8) +
  geom_point(size = 3, color = "blue") +
  scale_x_log10(breaks = c(0.5, 1, 2, 3), limits = c(0.2, 4)) +
  labs(x = "Odds Ratio (95% CI)", y = "",
       title = "Subgroup Analysis: ALP and Genetic PD Status") +
  theme_minimal(base_size = 12) +
  theme(panel.border = element_rect(fill = NA, color = "black", linewidth = 0.5))

ggsave("output/figures/figure3_forest_plot.png", width = 10, height = 7, dpi = 300)

cat("\nFigure 3 prepared.\n")
