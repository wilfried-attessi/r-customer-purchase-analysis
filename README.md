# Customer spending · Predictive validation in R

I compared four regression models with a mean-only benchmark. A multiple regression using income, pages viewed, website visits and promotion usage gave the lowest error on this split.

## Held-out results

I used the same **4,000 training customers and 1,000 test customers** for every model, with seed 620. All errors are in the original units of purchase amount.

| Model | RMSE | MAE |
|---|---:|---:|
| Training mean | 22.011 | 17.757 |
| Income only | 18.163 | 14.792 |
| **Multiple regression** | **10.194** | **8.295** |
| Interaction between page views and visits | 10.206 | 8.305 |
| Log response with retransformation correction | 10.606 | 8.510 |

The interaction changed RMSE by just 0.012. I would keep the simpler specification and check stability across independent samples before deploying it. Associations between promotions and spending do not establish a causal effect.

**Why the numbers differ from the original write-up.** The earlier RMSE of 10.13 describes the fit on the full sample. [evaluate.R](evaluate.R) holds customers out, estimates the log-model smearing factor on the training sample only and puts all predictions back in purchase units. The full-sample diagnostics in [customer_purchase_analysis.R](customer_purchase_analysis.R) serve a separate purpose.

## Run it

```sh
Rscript test_evaluate.R
```

The test builds invented records in base R and verifies reproducibility, sample size, input constraints and the prediction scale.

For a compatible workbook, install `readxl` and run `Rscript evaluate.R path/to/workbook.xlsx`. Use the sheet `marketing_analytics_dataset_500` with `Income`, `PagesViewed`, `WebsiteVisits`, `PromoUsed` and a positive `PurchaseAmount`. If present, customer IDs must be unique.

The broader diagnostic script also requires `dplyr`, `lmtest` and `car`. Set `MARKETING_FILE` to your local workbook. No input data are included.
