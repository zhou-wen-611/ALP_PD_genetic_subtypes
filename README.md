# ALP_PD_genetic_subtypes
# ALP Levels and Parkinson's Disease Genetic Subtypes: A Threshold Effect

This repository contains the R code used for the analyses presented in the manuscript:

**"Association of Alkaline Phosphatase Levels with Parkinson's Disease Genetic Subtypes: A Threshold Effect"**

## Repository Structure

```
├── code/                    # All R scripts for analysis
│   ├── 01_data_loading.R    # Load PPMI data
│   ├── 02_data_cleaning.R   # Data preprocessing and missing data handling
│   ├── 03_descriptive.R     # Descriptive statistics and Table 1
│   ├── 04_primary_analysis.R # Primary logistic regression (continuous ALP)
│   ├── 05_tertile_spline.R  # Tertile, spline, and threshold analyses
│   ├── 06_subgroup.R        # Subgroup analyses
│   ├── 07_sensitivity.R     # Sensitivity analyses (complete-case, liver/kidney)
│   └── 08_figures_tables.R  # Generate all figures and tables
├── data/                    # Data directory (data not included)
├── output/                  # Generated outputs
│   ├── figures/
│   └── tables/
└── README.md
```

## Data Availability

The data used in this study are from the **Parkinson's Progression Markers Initiative (PPMI)** database. Data can be accessed at:
[https://www.ppmi-info.org/access-data-specimens/download-data](https://www.ppmi-info.org/access-data-specimens/download-data)

## Software Requirements

- R version 4.2.2 or higher
- Required R packages:
  - `mice` (multiple imputation)
  - `rms` (restricted cubic spline)
  - `segmented` (threshold analysis)
  - `ggplot2` (visualization)
  - `tableone` (descriptive tables)
  - `pROC` (ROC analysis)
  - `car` (VIF diagnostics)

## Instructions

1. Download PPMI dataset and place it in the `data/` folder.
2. Update the file path in `01_data_loading.R` to point to your local data file.
3. Run the scripts in numerical order.

## Contact

For questions regarding the code, please contact the corresponding author.

## License

MIT License
