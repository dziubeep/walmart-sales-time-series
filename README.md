# Walmart Retail Sales: Time Series Analysis and Forecasting (R)

Coursework for the *Time Series Analysis* course (VILNIUS TECH, Data Analysis Technologies, 2026).
Five classical time series models are built for monthly Walmart unit sales, checked with residual
diagnostics, compared, and the best one is used for a 12-month forecast.

The full report (in Lithuanian) is in [`report/Kursinis_darbas.pdf`](report/Kursinis_darbas.pdf).

![12-month forecast of the best model](results/17_Geriausio_Mod3_Prognoze.png)

## Data

- Source: [M5 Forecasting – Accuracy](https://www.kaggle.com/competitions/m5-forecasting-accuracy/data) (Kaggle, 2020),
  files `sales_train_evaluation.csv` and `calendar.csv`.
- 30,490 daily item-level sales series from Walmart stores in California, Texas and Wisconsin were summed
  into **total daily unit sales** and then aggregated to **months**.
- Incomplete months (January 2011 and May 2016) were removed, leaving **63 monthly observations
  (February 2011 – April 2016)**.
- The data is not included in this repository (competition rules and file size). See [Reproduce](#reproduce).

## Methods

| # | Model | Idea |
|---|---|---|
| 1 | Additive decomposition + AR(1) | cubic polynomial trend, monthly seasonal dummies, AR(1) for the residual component |
| 2 | Additive SARIMA(0,1,4)(0,1,0)[12] | Box–Jenkins procedure on the original series |
| 3 | Multiplicative decomposition + AR(4) | same as model 1 on the log series, back-transformed with `exp()` |
| 4 | Multiplicative SARIMA(0,1,4)(0,1,0)[12] | Box–Jenkins procedure on the log series |
| 5 | X-13ARIMA-SEATS | automatic seasonal adjustment and ARIMA modelling (`seasonal` package) |

Checks used along the way: outlier dummy test, augmented Dickey–Fuller test for stationarity,
ACF/PACF for model identification, Shapiro–Wilk (normality) and Ljung–Box (lag 12, white noise) for residuals.

## Results

| Model | MAPE, % | Shapiro–Wilk p | Ljung–Box p | AIC |
|---|---:|---:|---:|---:|
| 1. Additive AR(1) | 2.23 | 0.952 | **0.015** | 1473.2 |
| 2. Additive SARIMA(0,1,4) | 2.26 | 0.397 | 0.464 | 1209.6 |
| **3. Multiplicative AR(4)** | **1.84** | 0.985 | 0.559 | −286.2 |
| 4. Multiplicative SARIMA(0,1,4) | 2.49 | 0.272 | 0.584 | −175.2 |
| 5. X-13ARIMA-SEATS | 2.20 | 0.376 | 0.112 | 1192.0 |

- **Best model: multiplicative decomposition with AR(4) residuals.** It is the only model with MAPE below 2 %,
  and its residuals pass both the normality and the white-noise tests.
- Model 1 fails the Ljung–Box test (p = 0.015), so autocorrelation is left in its residuals.
- The series has a clear upward trend and yearly seasonality (peak in July, low in October).
- The outlier candidate at t = 22 is not significant once the cubic trend is in the model (p = 0.103).

Full R output: [`results/Kodo_rezultatai.txt`](results/Kodo_rezultatai.txt). All figures: [`results/`](results/).

## Limitations

- MAPE is computed on the fitted (in-sample) values; no hold-out period was used.
- AIC is only comparable between models on the same scale (models 1, 2, 5 on the original scale;
  models 3, 4 on the log scale).
- The cubic trend makes the 12-month forecast (May 2016 – April 2017) rise steeply, so long-horizon
  extrapolation should be treated with caution.

## Reproduce

1. Download `sales_train_evaluation.csv` and `calendar.csv` from the
   [Kaggle competition page](https://www.kaggle.com/competitions/m5-forecasting-accuracy/data) into `data/`.
2. Install the packages:
   ```r
   install.packages(c("forecast", "tseries", "lmtest", "seasonal"))
   ```
3. Run from the repository root:
   ```
   Rscript R/Laiko_eiluciu_kursinis.R
   ```
   Figures are written to `results/`. Tested with R 4.5.1.

## Structure

```
R/Laiko_eiluciu_kursinis.R   analysis script (comments in Lithuanian)
results/                     figures and full R output
report/Kursinis_darbas.pdf   written report (Lithuanian)
data/                        put the Kaggle CSV files here (not tracked)
```
