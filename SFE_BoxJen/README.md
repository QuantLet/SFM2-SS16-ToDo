<div style="margin: 0; padding: 0; text-align: center; border: none;">
<a href="https://quantlet.com" target="_blank" style="text-decoration: none; border: none;">
<img src="https://github.com/StefanGam/test-repo/blob/main/quantlet_design.png?raw=true" alt="Header Image" width="100%" style="margin: 0; padding: 0; display: block; border: none;" />
</a>
</div>


# SFE_BoxJen · Box–Jenkins method

Sophie Stadlinger, Karolina Stanczak and Megang Junile · Statistics of Financial Markets II

## Reproduce the Chapter 36 slides

Run these commands from this folder in a Python 3.13 environment.

```sh
python -m pip install -r requirements.txt
python SFE_BoxJen.py
```

The script plots the supplied 5,000 observations and fitted innovations from series.csv. It recomputes both ACF/PACF panels and checks every RGBA pixel against the Keynote images. The checks include transparency. It also fits ARMA(2,0) and ARMA(2,1) independently. The residual figure uses the original R innovations to avoid differences between optimisers.

The reference run used Anaconda Python 3.13.9 on macOS, Matplotlib 3.10.6 with Agg and FreeType 2.13.3. Different font renderers can change pixels even when the statistics agree.

## Regenerate the data

Run `Rscript SFE_BoxJen.R` from this folder to overwrite series.csv using seed 231. The reference run used R 3.5.2 with base R and stats. Use the committed CSV for exact figure replication across R versions.

The simulation uses AR coefficients 0.68 and −0.32 and MA coefficient 0.24. R estimates six mixed models and a pure AR(2) alternative. The lag-12 Ljung–Box p-values are 0.454 for ARMA(2,1) and below 0.001 for ARMA(2,0). A separate exercise fits the first 4,500 observations and evaluates 500 one-step forecasts against two benchmarks.

## Keynote figures

### Slide 4 · Simulated series
![Simulated ARMA series](ts.png)

### Slide 14 · Sample correlations
![Sample ACF and PACF](acf_pacf.png)

### Slide 20 · Residual diagnostics
![Residual ACF and PACF](best_resid.png)
