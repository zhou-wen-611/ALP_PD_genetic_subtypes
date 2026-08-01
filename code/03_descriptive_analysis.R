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

# Define variables
# Categorical variables
cat_vars <- c("sex", "race", "pd_subtype")

# Continuous variables
cont_vars <- c("age", "BMI", "ALP", "serum_glucose", "serum_uric_acid", 
               "creatinine", "AST", "UPDRS3", "disease_duration", "HY_stage")

# Create Table 1: Descriptive statistics by PD subtype
table1 <- CreateTableOne(
  vars = c(cont_vars, cat_vars),
  strata = "pd_subtype",
  data = data,
  factorVars = cat_vars,
  includeNA = FALSE
)

# Print Table 1
print(table1, showAllLevels = TRUE, formatOptions = list(big.mark = ","))

# Save Table 1 to CSV
table1_df <- print(table1, showAllLevels = TRUE, printToggle = FALSE, 
                   noSpaces = TRUE, quote = FALSE)
write_csv(as.data.frame(table1_df), "output/tables/table1_descriptive.csv")

################################################################################
# Group comparisons
################################################################################

# Create a function to compare groups
compare_groups <- function(data, var, group_var) {
  if (is.numeric(data[[var]])) {
    # Test for normality
    shapiro_p <- shapiro.test(data[[var]])$p.value
    if (shapiro_p > 0.05) {
      # t-test
      test_result <- t.test(data[[var]] ~ data[[group_var]])
      p_value <- test_result$p.value
      method <- "t-test"
    } else {
      # Mann-Whitney U test
      test_result <- wilcox.test(data[[var]] ~ data[[group_var]])
      p_value <- test_result$p.value
      method <- "Mann-Whitney U test"
    }
  } else {
    # Chi-square test for categorical
    test_result <- chisq.test(table(data[[var]], data[[group_var]]))
    p_value <- test_result$p.value
    method <- "Chi-square test"
  }
  return(list(method = method, p_value = p_value))
}

# Calculate p-values for all variables
p_values <- list()
for (var in c(cont_vars, cat_vars)) {
  result <- compare_groups(data, var, "pd_subtype")
  p_values[[var]] <- result$p_value
}

# Display p-values
print(p_values)
