################################################################################
# 03_descriptive_analysis.R
# Descriptive statistics, Table 1, and group comparisons
################################################################################

rm(list = ls())

library(tidyverse)
library(tableone)
library(kableExtra)

# Load first imputed dataset
data <- readRDS("data/imputed_dataset_1.rds")

# Define variables (匹配 Table 1)
# Categorical variables
cat_vars <- c("sex", "race", "pd_subtype")

# Continuous variables (Table 1中包含的变量)
cont_vars <- c("age", "BMI", "age_onset", "UPDRS3", "serum_glucose", 
               "serum_uric_acid", "AST", "ALT", "creatinine", 
               "calcium", "ALP")

# For HY stage - treat as ordered categorical
data$HY_stage <- factor(data$HY_stage, ordered = TRUE)

# Create Table 1: Descriptive statistics by PD subtype
table1 <- CreateTableOne(
  vars = c(cont_vars, cat_vars, "HY_stage"),
  strata = "pd_subtype",
  data = data,
  factorVars = c(cat_vars, "HY_stage"),
  includeNA = FALSE
)

# Print Table 1
print(table1, showAllLevels = TRUE, formatOptions = list(big.mark = ","))

# Save Table 1 to CSV
table1_df <- print(table1, showAllLevels = TRUE, printToggle = FALSE, 
                   noSpaces = TRUE, quote = FALSE)
write_csv(as.data.frame(table1_df), "output/tables/table1_descriptive.csv")

# For Table 1 in the manuscript, you can also generate a formatted version
# using kableExtra

################################################################################
# Group comparisons (计算p值)
################################################################################

# 按Table 1格式计算p值
# 连续变量：正态分布用t-test，非正态用Mann-Whitney U test
# 分类变量：用chi-square test或Fisher's exact test
# HY stage：用Wilcoxon rank sum test

p_values <- list()
for (var in cont_vars) {
  # 检查正态性
  shapiro_p <- shapiro.test(data[[var]])$p.value
  if (shapiro_p > 0.05) {
    p_values[[var]] <- t.test(data[[var]] ~ data$pd_subtype)$p.value
  } else {
    p_values[[var]] <- wilcox.test(data[[var]] ~ data$pd_subtype)$p.value
  }
}

# 分类变量
for (var in cat_vars) {
  p_values[[var]] <- chisq.test(table(data[[var]], data$pd_subtype))$p.value
}

# HY stage
p_values[["HY_stage"]] <- wilcox.test(as.numeric(data$HY_stage) ~ data$pd_subtype)$p.value

# Display p-values
print(p_values)

cat("Descriptive analysis complete.\n")
