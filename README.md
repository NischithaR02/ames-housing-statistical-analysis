# Ames Housing Statistical Analysis (R)

MSc Data Science and Analytics coursework, Cardiff University (73.3%).

## Data
2,930 house sales from Ames, Iowa, with 74 variables (the `ames` dataset from the modeldata package).

## Key findings
- A multiple regression with 6 predictors explained **79%** of the variation in log sale price (R² 0.79).
- It held up on unseen data: **R² 0.81** on a 20% test set, with a typical error of about **$35,000**.
- Homes with central air sold for **$186k** on average, against **$102k** without (Welch t-test, p < 0.001).
- Holding the other predictors fixed, each extra garage space went with about **10%** higher price, and central air with about **18.5%**.
- Each extra 100 sq ft of living area went with about **3%** higher price.
- Prices differed clearly across the 10 largest neighbourhoods (Kruskal-Wallis, p < 0.001). Median prices ranged from **$119,900** (Old Town) to **$317,750** (Northridge Heights).
- Sale prices were right-skewed. A log-normal fit beat a normal fit on AIC, so the model uses log price.
- Every VIF was below 2.1, so the predictors were not strongly correlated with each other.

## Methods
EDA, distribution fitting (normal, log-normal, gamma), hypothesis tests (Welch t-test, Kruskal-Wallis with pairwise Wilcoxon), multiple linear regression, residual and Cook's distance diagnostics, 80/20 train-test split.

## How to run
Run the scripts in the `R` folder in order, from `00_setup.R` to `04_regression.R`. The setup script installs any missing packages and loads the data.

## Files
- `R/` analysis scripts 00 to 04
- `Figures/` charts as PDF

## Tools
R, tidyverse (dplyr, ggplot2), fitdistrplus, car, caret, modeldata

## Author
Nischitha Raveendra, MSc Data Science and Analytics, Cardiff University
