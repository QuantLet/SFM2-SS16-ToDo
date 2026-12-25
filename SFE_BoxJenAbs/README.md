# Box–Jenkins forecasts of absolute daily DAX returns

Chapter 36 of Statistics of Financial Markets. The exercise asks whether past returns improve a forecast of the magnitude of the next daily DAX log return.

## Data

GDAXI.csv contains 2,279 trading dates and DAX closing levels without a header. The file comprises all observations from 2 January 2018 to 21 December 2026 in the [archived Yahoo Finance ^GDAXI series](https://github.com/achl0902-web/back-testing/blob/1299711f0c0449f0dd10d70bc22285e90e72384e/qld/data/macro/Y_GDAXI.csv). No interpolation or weekend rows enter the calculation.

## Reproduction

Run these commands from this directory. The CSV is included, so the results do not depend on a changing online feed.

```sh
python -m pip install -r requirements.txt
python SFE_BoxJenAbs.py
Rscript SFE_BoxJenAbs.R
```

Python generates the transparent plots and checks every RGBA pixel against the lecture figures. Different rendering libraries can affect the hashes. R independently fits the nine models and checks forecast accuracy. Small numerical differences arise from optimisation.

## Estimation and testing

Take the absolute value of 100 times the daily log price change. Estimate all ARMA orders with zero to two lags per component by Gaussian maximum likelihood on 2,029 observations through 30 December 2025. The dashed lines mark approximate pointwise 95% white noise limits. Both AIC and BIC select ARMA(1,2). ARMA(2,2) trails by 1.31 AIC units. The Ljung–Box statistic for 12 lags is 30.10 with 9 degrees of freedom. Dependence remains, and volatility clustering makes conventional reference probabilities approximate.

Keep coefficients fixed from 2 January through 21 December 2026. Each forecast uses data only through the preceding trading day. Filter the observed return into the next forecast. Errors below are in percentage points across 249 dates.

| Forecast | RMSE | MAE |
|---|---:|---:|
| ARMA(1,2) | 0.6917 | 0.5217 |
| Training mean | 0.6906 | 0.5275 |
| Training median | 0.7322 | 0.5254 |
| Previous magnitude | 0.8455 | 0.6259 |

Negative cumulative loss differences favour ARMA over the training mean. Two-sided normal tests on average daily loss differences use Newey–West standard errors with five lags and Bartlett weights. The approximate p-values are 0.94 for squared errors and 0.69 for absolute errors. Neither gives clear evidence of an advantage over the mean in this test period.

![Training ACF and PACF](DAX_dependence.png)
![Forecasts and realised magnitudes](DAX_forecasts.png)
![Cumulative loss differences](DAX_losses.png)
