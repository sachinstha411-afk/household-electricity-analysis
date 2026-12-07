# Household Electricity Consumption Analysis (CPS5004)

Analysis of six months of hourly household electricity data (January to June 2023) for EcoGrid Solutions, to find the drivers of Global Active Power and to forecast future consumption.

## Project structure

| Path | Purpose |
|---|---|
| `main.R` | Runs the full analysis in order |
| `R/00_setup.R` | Loads packages and shared helper functions |
| `R/01_preprocessing.R` | Timestamp conversion, missing values (imputeTS), IQR outlier capping, feature engineering, hourly and daily aggregation |
| `R/02_eda.R` | Descriptive statistics and exploratory plots |
| `R/03_regression_anova.R` | Linear regression, VIF, ANOVA across seasons, weekdays/weekends and time of day |
| `R/04_arima_forecasting.R` | ARIMA models evaluated with RMSE, MAE and R² against benchmarks |
| `R/05_machine_learning.R` | Linear Regression, Random Forest and Gradient Boosting (caret, randomForest, xgboost) with accuracy, precision, recall, ROC and AUC |
| `R/06_factor_importance.R` | Compares variable importance across regression, ANOVA and ML models |
| `data/` | Input dataset |
| `outputs/` | Generated figures and tables (created when the code runs) |

## How to run

1. Install R (4.3 or later) and RStudio or VS Code.
2. Open `HOUSEHOLD ELEC PROJ 5004.Rproj`.
3. Run `source("main.R")`. Missing packages are installed automatically.

In VS Code, press `Ctrl+Shift+B` to run the **Run R project** task in `.vscode/tasks.json`. From a terminal, run `Rscript main.R` in the project folder.

Figures are saved to `outputs/figures` and tables to `outputs/tables`.

## Code style

The code follows the tidyverse style guide and is checked with `lintr` using the settings in `.lintr` (line length 120). All charts share one colour palette and theme set in `R/00_setup.R`, and a fixed random seed (42) keeps the results reproducible.

## Packages

tidyverse, lubridate, forecast, caret, randomForest, xgboost, car, imputeTS, ggplot2.
