# Spain Macroeconomic Analysis

An academic R project exploring quarterly macroeconomic indicators in Spain and estimating year-over-year GDP growth using linear regression.

## Authors
Cebollero and Gimenez — Group 33, Universidad Carlos III de Madrid.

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

## Limitations
The original data were provided through the university course platform and are not included. The revised script has not been executed against those files. Year-over-year calculations assume consecutive quarterly observations. The economic climate categories are project-defined heuristics, not official recession classifications. Validation uses only 2024; performance may not generalize. Predictions require contemporaneous predictor values and are conditional estimates rather than unconditional forecasts. Scenario shocks are two percentage points for the IPI growth model or two percent of the IPI level for level-based models, with unemployment held fixed. No verified numerical results are reported here.

## Data and permissions
Do not redistribute course datasets without authorization. Obtain both authors’ agreement before making the repository public. No open-source license is granted by this README.
