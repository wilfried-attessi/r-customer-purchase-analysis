# r-customer-purchase-analysis
# Customer Purchase Behaviour Analysis (R)

Multiple linear regression to model customer spending (`PurchaseAmount`) from
demographic and behavioural predictors.

## Data
5,000 customers · 15 variables (income, website visits, pages viewed, promo usage, etc.).

## Approach
- Exploratory analysis (distributions, correlation, scatterplots, boxplots, IQR outliers)
- **3 candidate models**: simple regression, multiple regression, interaction & log models
- Diagnostics: normality (Shapiro-Wilk), homoscedasticity (Breusch-Pagan), multicollinearity (VIF), influential points (Cook's distance)
- Predictive accuracy (RMSE, MAE)

## Result
**Model 2** (multiple regression) selected — **R² = 0.78**, RMSE 10.13.
Promotions and online engagement are stronger spending drivers than demographics.

## Tools
R (lm, car, lmtest).

## Files
- [`customer_purchase_analysis.R`](customer_purchase_analysis.R) — full analysis script
- [Marketing report (PDF)](Repport%20marketing.pdf) — report with figures & interpretation

## Author
Wilfried Attessi — Master of Data Analytics
