# ALP Levels and Parkinson's Disease Genetic Subtypes: A Threshold Effect

This repository contains the complete R code for the analyses presented in:

**"Association of Alkaline Phosphatase Levels with Parkinson's Disease Genetic Subtypes: A Threshold Effect"**

## Repository Structure

```
├── README.md
├── .gitignore
├── ALP_PD_analysis.Rproj
├── data/                     # Place your PPMI data files here
├── code/
│   ├── 01_data_prep.R        # Data loading and preprocessing
│   ├── 02_imputation.R       # Multiple imputation
│   ├── 03_descriptive.R      # Descriptive statistics (Table 1)
│   ├── 04_primary.R          # Primary analysis (Table 2)
│   ├── 05_spline.R           # Spline and threshold (Figure 2, Table 3)
│   ├── 06_subgroup.R         # Subgroup analysis (Figure 3)
│   ├── 07_sensitivity.R      # Sensitivity analysis (Table 4)
│   ├── 08_performance.R      # Model performance (Supp Figure 1, Tables 1-2)
│   └── 09_calcium.R          # Calcium analyses (Supp Tables 3-4)
└── output/
    ├── figures/
    └── tables/
```

## Data

Place your PPMI data files in the `data/` folder. Update the file path in `01_data_prep.R` to match your file name and format.

## Software Requirements

- R version 4.2.2 or higher
- Required packages: `tidyverse`, `mice`, `rms`, `segmented`, `pROC`, `ResourceSelection`, `car`, `tableone`, `ggplot2`, `naniar`

## Instructions

1. Place your PPMI data file in the `data/` folder
2. Update the file path and variable names in `01_data_prep.R`
3. Run scripts in numerical order (01 to 09)

## License

MIT License
