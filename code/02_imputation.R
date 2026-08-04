################################################################################
# 02_imputation.R
# Multiple imputation by chained equations (MICE)
################################################################################

rm(list = ls())

library(tidyverse)
library(mice)
library(naniar)

# Load data
ppmi_data <- readRDS("data/ppmi_data_selected.rds")

cat("Data loaded. Total participants:", nrow(ppmi_data), "\n")

################################################################################
# Recode variables
################################################################################

ppmi_data$pd_subtype <- factor(ppmi_data$pd_subtype)
ppmi_data$sex <- factor(ppmi_data$sex)
ppmi_data$race <- factor(ppmi_data$race)
ppmi_data$HY_stage <- factor(ppmi_data$HY_stage, ordered = TRUE)

# Check missing data
cat("\nMissing data summary:\n")
miss_summary <- miss_var_summary(ppmi_data)
print(miss_summary)

# Save missing summary
write_csv(miss_summary, "output/tables/missing_data_summary.csv")

# Visualize missing data
gg_miss_var(ppmi_data) +
  labs(title = "Missing Data Proportion by Variable") +
  theme_minimal()
ggsave("output/figures/missing_data_pattern.png", width = 10, height = 6, dpi = 300)

################################################################################
# Multiple imputation
################################################################################

cat("\nRunning multiple imputation...\n")
set.seed(2025)

# Define imputation methods
init <- mice(ppmi_data, maxit = 0, printFlag = FALSE)
meth <- init$method

# Continuous variables: predictive mean matching
cont_vars <- c("ALP", "age", "BMI", "serum_glucose", "serum_uric_acid",
               "creatinine", "AST", "ALT", "calcium", "UPDRS3",
               "disease_duration", "age_onset")
for (var in cont_vars) {
  if (var %in% names(meth)) meth[var] <- "pmm"
}

# Categorical variables: logistic regression
for (var in c("sex", "race")) {
  if (var %in% names(meth)) meth[var] <- "logreg"
}

meth["PATNO"] <- ""

# Run imputation
imp_data <- mice(
  ppmi_data,
  m = 5,
  maxit = 50,
  method = meth,
  seed = 2025,
  printFlag = TRUE
)

# Check convergence
plot(imp_data)
ggsave("output/figures/mice_convergence.png", width = 10, height = 8, dpi = 300)

# Save imputation object
saveRDS(imp_data, file = "data/imp_data.rds")

# Extract datasets
for (i in 1:5) {
  write_csv(complete(imp_data, action = i), paste0("data/imputed_dataset_", i, ".csv"))
}

# Save first dataset for primary analysis
imp1 <- complete(imp_data, action = 1)
saveRDS(imp1, file = "data/imputed_dataset_1.rds")

cat("\nMultiple imputation complete. 5 datasets generated.\n")
