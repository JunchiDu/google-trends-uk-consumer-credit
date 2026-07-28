[README.md](https://github.com/user-attachments/files/30457013/README.md)
# Can iPhone Google Trends Nowcast UK Consumer Credit?

ARIMAX time-series analysis testing whether iPhone-related search interest leads monthly changes in UK consumer credit — coursework project, MSc Business and Finance, Warwick Business School (Big Data Analytics).

## Question

Does search interest around new iPhone releases ("iphone", "new iphone", "apple event") help nowcast or forecast month-to-month changes in UK consumer credit?

## Data

- **Dependent variable:** Bank of England monthly net consumer credit lending to individuals (seasonally adjusted, £m), series LPMB3PS — [source](https://www.bankofengland.co.uk/boeapps/database)
- **Explanatory variables:** Monthly Google Trends indices (UK) for "iphone", "new iphone", "apple event" — [source](https://trends.google.com/trends)
- 120 monthly observations, 2016–2026, aligned by date

## Method

- Augmented Dickey-Fuller tests to check stationarity of all series (raw levels and first differences)
- 9 candidate models estimated via `auto.arima()`: an ARIMA baseline, 4 same-month ARIMAX specifications, and 4 one-month-lagged ARIMAX specifications
- Model selection via AIC/BIC
- Residual diagnostics via Ljung-Box test
- Out-of-sample evaluation via an 80/20 train/test split, scored on RMSE, MAE, and Theil's U

## Key findings

- All four Google Trends series were non-stationary in levels but stationary after first differencing
- Same-month Google Trends variables did not improve on the ARIMA baseline (AIC ≈ unchanged)
- One-month-lagged Google Trends variables reduced AIC by ~13 points relative to baseline — the three single-lag specifications tied for best fit, suggesting the three search terms carry overlapping information
- All selected models passed Ljung-Box residual diagnostics (p > 0.05, no remaining autocorrelation)
- Out-of-sample forecast accuracy showed only marginal, mixed improvement over the baseline (lower MAE, slightly higher RMSE)
- **Conclusion:** iPhone-related search activity is a weak, one-month-delayed leading indicator of UK consumer credit — informative in direction, but with limited practical forecasting power

## Tech stack

R — `forecast`, `tseries`, `tidyverse`, `lubridate`

## Repo structure

```
├── analysis.R          # full pipeline: load → ADF tests → fit 9 models → compare → diagnostics → forecast
├── report.pdf           # full write-up with methodology, tables, and figures
└── README.md
```

## Limitations

- UK consumer credit is an aggregate measure, not iPhone-specific spending — any relationship reflects general consumption/borrowing behaviour, not a direct causal link to iPhone purchases
- Only 3 search terms tested; broader Google Trends categories might perform differently
- ~10 years of data spans a limited number of iPhone release cycles, and includes the COVID-19 shock (large residual spike, early 2020) which the model does not fully absorb

## Data note

Both data sources are public. Raw series are not redistributed here beyond what's needed to reproduce the analysis — see links above to pull the original data.
