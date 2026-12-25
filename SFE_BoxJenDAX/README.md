# Box–Jenkins forecasts of daily DAX returns

Chapter 36 of Statistics of Financial Markets. The exercise asks whether past returns improve a forecast of the next daily DAX log return.

## Data

GDAXI.csv contains 2,279 trading dates and DAX closing levels without a header. The file comprises all observations from 2 January 2018 to 21 December 2026 in the [archived Yahoo Finance ^GDAXI series](https://github.com/achl0902-web/back-testing/blob/1299711f0c0449f0dd10d70bc22285e90e72384e/qld/data/macro/Y_GDAXI.csv). No interpolation or weekend rows enter the calculation.

## Reproduction

Run these commands from this directory. The CSV is included, so the results do not depend on a changing online feed.

```sh
python -m pip install -r requirements.txt
python SFE_BoxJenDAX.py
Rscript SFE_BoxJenDAX.R
```

Python produces the three transparent PNG files and compares their RGBA pixels with the images in Keynote. The reference environment used Anaconda Python 3.13.9 on macOS, Matplotlib Agg and FreeType 2.13.3. Other font renderers can alter pixels. Base R independently checks model selection and forecasting. Different optimisers can affect the final decimals.

## Forecast exercise

Compute 100 times the first difference of the log index. Estimate the nine combinations of zero to two AR and MA lags on 2,029 returns through 30 December 2025. The ADF regressions include a constant and use AIC to choose the augmentation lag. The dashed ACF lines show approximate pointwise white-noise limits of plus or minus 1.96 divided by the square root of the training size. Volatility clustering can affect these limits and the usual Ljung–Box reference distribution.

AIC selects AR(2) by just 0.12 over MA(2). BIC selects a constant mean. Keep parameters fixed and update the lags with observed returns after each trading day. The test period runs from 2 January to 21 December 2026.

| One-day forecast | RMSE in percentage points |
|---|---:|
| AR(2) | 1.0804 |
| Constant mean | 1.0719 |
| Zero | 1.0720 |

The cumulative loss difference sums the AR squared errors less the constant-mean squared errors. It ends at 4.5534 squared percentage points. The ordering describes this sample. It does not establish a statistically significant difference in forecast accuracy.

![DAX closes and log returns](DAX_returns.png)
![Autocorrelations of returns and their absolute values](DAX_acf.png)
![Cumulative difference in squared errors](DAX_loss.png)
