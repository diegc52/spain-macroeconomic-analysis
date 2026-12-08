# Spain Macroeconomic Analysis

An academic R project exploring quarterly macroeconomic indicators in Spain and estimating year-over-year GDP growth using linear regression.

## Author
Diegc52

## Methodology
- Clean and chronologically sort quarterly macroeconomic data.
- Explore GDP, inflation, unemployment, exports, imports, tourism and industrial production through descriptive statistics, time series, histograms, boxplots and correlations.
- Classify economic conditions and summarize tourism and trade patterns.
- Compare three linear models using pre-2024 training data and 2024 validation RMSE: unemployment plus industrial production index (IPI), IPI alone, and year-over-year IPI growth.
- Refit the lowest-RMSE model and estimate GDP growth for the supplied test periods. Explore conditional scenarios, not causal effects.

## Run locally
Install R and the dependencies:

```r
install.packages(c("ggplot2", "reshape2", "dplyr"))
```

Place the authorized original CSV files in `data/` as `datos.csv`, `los_datos_train.csv` and `los_datos_test.csv`. The script expects semicolon-separated Latin-1 files with the original column order and quarterly period format. Run from the repository root:

```sh
Rscript analysis.R
```

Figures are saved to `figures/` and tables to `results/`.


## Data and permissions
Do not redistribute course datasets without authorization. Obtain author agreement before making the repository public. No open-source license is granted by this README.
