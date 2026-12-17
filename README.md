# WaveST web application

**Wavelet-Based Spatial Time Series Models** (WaveSARIMA and WaveSNN): an R Shiny web application for the R package [WaveST](https://CRAN.R-project.org/package=WaveST).
Developed at ICAR-Indian Agricultural Statistics Research Institute, New Delhi.

## Run locally

```r
setwd("path/to/WaveST_App")
source("install_packages.R")   # once
shiny::runApp()
```

## Tabs

- **Home**: the method in brief.
- **Model**: seven steps:
  1. Upload the data.
  2. Set up the spatial matrix.
  3. Descriptive statistics.
  4. Train-test split.
  5. Choose the model(s).
  6. Set the hyperparameters.
  7. Results.
- **Instructions**: how to use the tool.
- **Developers**: the team.

## Input

- **Data**: one numeric column per location (market, district, station), with an optional time column in any format.
- **Spatial matrix W** (k × k): upload it (CSV/Excel, with or without location names), build it from coordinates (inverse distance, k nearest neighbours, distance band), or use equal weights.

## Method (as in WaveST)

1. Spatial transform `B = Data %*% W`.
2. Lags 1..L of `Data` and of `B`.
3. MODWT sub-series W1..WJ and VJ of every lagged column.
4. A time-ordered train/test split.
5. Fit the models:
   - **WaveSARIMA**: `forecast::auto.arima()` with the wavelet regressors.
   - **WaveSNN**: `neuralnet` with a grid of hidden layers, thresholds, stepmax values and algorithms.
6. Report RMSE, MAE, R² and MAPE on the training and test sets.

Lag and wavelet level can each be a single value or a range, and several wavelet filters can be compared. The best setting is kept for each location and model.

## Differences from WaveST 0.1.0

- `tsutils::lagmatrix()` is included in `R/wavest_engine.R`, so `tsutils` (and its dependencies `MAPA` and `smooth`) is not needed.
- `WaveSNN()` in WaveST 0.1.0 stops with `number of rows of matrices must match`. This is because `cbind(LagD, WaveletSeriesAB)` joins the lagged data before the rows with missing lags are removed. Here the lagged data are aligned with the wavelet features, as `WaveSARIMA()` does.
- Optional extras:
  - a seasonal period for auto.arima;
  - min-max scaling for the neural network (on by default);
  - a choice of selection criterion.

## Files

- `app.R`: user interface and server.
- `R/wavest_engine.R`: the models.
- `R/data_utils.R`: reading files and the spatial matrix.
- `R/plots.R`: the plots.
- `www/`: styles and images.
- `sample_data/`: simulated sample files (monthly prices in five markets, a spatial matrix and coordinates).
