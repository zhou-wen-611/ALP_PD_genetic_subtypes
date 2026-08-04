################################################################################
# 03_descriptive.R
# Descriptive statistics (Table 1)
################################################################################

rm(list = ls())

library(tidyverse)
library(tableone)

# Load first imputed dataset
data <- readRDS("data/imputed_dataset_1.rds")

cat("Total participants:", nrow(data), "\n")
cat("Genetic PD:", sum(data$pd_subtype == "Genetic", na.rm = TRUE), "\n")
cat("Sporadic PD:", sum(data$pd_subtype == "Sporadic", na.rm = TRUE), "\n")

################################################################################
# Define variables
################################################################################

cat_vars <- c("sex", "race", "pd_subtype")
cont_vars <- c("age", "BMI", "age_onset", "UPDRS3", "serum_glucose",
               "serum_uric_acid", "AST", "ALT", "creatinine",
               "calcium", "ALP")
ord_vars <- c("HY_stage")

data$HY_stage <- factor(data$HY_stage, ordered = TRUE)

################################################################################
# Create Table 1
################################################################################

table1 <- CreateTableOne(
  vars = c(cont_vars, cat_vars, ord_vars),
  strata = "pd_subtype",
  data = data,
  factorVars = c(cat_vars, ord_vars),
  includeNA = FALSE,
  test = TRUE
)

print(table1, showAllLevels = TRUE)

# Save
table1_print <- print(table1, showAllLevels = TRUE, printToggle = FALSE,
                      noSpaces = TRUE, quote = FALSE)
write_csv(as.data.frame(table1_print), "output/tables/table1_descriptive.csv")

cat("\nTable 1 saved.\n")
