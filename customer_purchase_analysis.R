# Customer Purchase Behaviour Analysis
# Multiple linear regression on 5,000 customers to explain PurchaseAmount.
#
# Data: place the Excel file in data/ (not included in this repository).

library(readxl)
library(dplyr)
library(lmtest)  # bptest
library(car)     # vif

# ------------------------------------------------------------
# 1. Load and inspect
# ------------------------------------------------------------
df <- read_excel(Sys.getenv("MARKETING_FILE", "data/marketing_analytics.xlsx"),
                 sheet = "marketing_analytics_dataset_500")

str(df)
summary(df)
colSums(is.na(df))

# Categorical variables as factors
df$Gender    <- as.factor(df$Gender)
df$Region    <- as.factor(df$Region)
df$PromoUsed <- as.factor(df$PromoUsed)
df$Churn     <- as.factor(df$Churn)

# ------------------------------------------------------------
# 2. Choose the dependent variable
# ------------------------------------------------------------
par(mfrow = c(1, 2))

hist(df$PurchaseAmount, probability = TRUE, main = "PurchaseAmount", col = "lightgray")
curve(dnorm(x, mean = mean(df$PurchaseAmount), sd = sd(df$PurchaseAmount)),
      col = "red", lwd = 2, add = TRUE)

hist(df$SatisfactionScore, probability = TRUE, main = "SatisfactionScore", col = "lightgray")
curve(dnorm(x, mean = mean(df$SatisfactionScore), sd = sd(df$SatisfactionScore)),
      col = "blue", lwd = 2, add = TRUE)

par(mfrow = c(1, 1))

# Coefficient of variation
cv <- function(x) sd(x) / mean(x)
cv(df$PurchaseAmount)
cv(df$SatisfactionScore)

# ------------------------------------------------------------
# 3. Correlations and multicollinearity pre-check
# ------------------------------------------------------------
num_for_corr <- df %>%
  select(PurchaseAmount, Income, PagesViewed, WebsiteVisits, TimeOnSite,
         Clicks, AdImpressions, EmailOpens, Age)
round(cor(num_for_corr, use = "complete.obs"), 3)

iv_subset <- df[, c("Income", "PagesViewed", "WebsiteVisits", "TimeOnSite")]
round(cor(iv_subset, use = "complete.obs"), 3)

# ------------------------------------------------------------
# 4. Exploratory plots
# ------------------------------------------------------------
plot(df$Income, df$PurchaseAmount)
plot(df$PagesViewed, df$PurchaseAmount)
plot(df$WebsiteVisits, df$PurchaseAmount)

boxplot(PurchaseAmount ~ PromoUsed, data = df,
        main = "PurchaseAmount by PromoUsed", xlab = "PromoUsed (0 = No, 1 = Yes)")
boxplot(PurchaseAmount ~ Gender, data = df, main = "PurchaseAmount by Gender")
boxplot(PurchaseAmount ~ Region, data = df, main = "PurchaseAmount by Region")

# ------------------------------------------------------------
# 5. Outliers (IQR rule on the dependent variable)
# ------------------------------------------------------------
q1 <- quantile(df$PurchaseAmount, 0.25)
q3 <- quantile(df$PurchaseAmount, 0.75)
iqr <- q3 - q1
outlier_idx <- which(df$PurchaseAmount < q1 - 1.5 * iqr |
                     df$PurchaseAmount > q3 + 1.5 * iqr)
length(outlier_idx)
head(df[outlier_idx, c("PurchaseAmount", "Income", "PagesViewed",
                       "WebsiteVisits", "PromoUsed")], 10)

# ------------------------------------------------------------
# 6. Models
# ------------------------------------------------------------
# Model 1: baseline
m1 <- lm(PurchaseAmount ~ Income, data = df)
summary(m1)
confint(m1)

# Model 2: multiple regression
m2 <- lm(PurchaseAmount ~ Income + PagesViewed + WebsiteVisits + PromoUsed, data = df)
summary(m2)
confint(m2)

anova(m1, m2)

# Model 3: interaction term
m3 <- lm(PurchaseAmount ~ Income + PagesViewed + WebsiteVisits + PromoUsed +
           PagesViewed:WebsiteVisits, data = df)
summary(m3)
AIC(m2, m3)

# Model 3b: log-transformed dependent variable
m3b <- lm(log(PurchaseAmount) ~ Income + PagesViewed + WebsiteVisits + PromoUsed, data = df)
summary(m3b)
# AIC values for different response scales are not directly comparable.
# evaluate.R provides a held-out comparison on the original scale.

# ------------------------------------------------------------
# 7. Diagnostics
# ------------------------------------------------------------
par(mfrow = c(1, 3))
plot(m1, which = 1, main = "Model 1")
plot(m2, which = 1, main = "Model 2")
plot(m3b, which = 1, main = "Model 3b (log)")

plot(m1, which = 2, main = "Model 1")
plot(m2, which = 2, main = "Model 2")
plot(m3b, which = 2, main = "Model 3b (log)")

plot(m1, which = 4, main = "Model 1")
plot(m2, which = 4, main = "Model 2")
plot(m3b, which = 4, main = "Model 3b (log)")
par(mfrow = c(1, 1))

run_diagnostics <- function(model, name) {
  cat("\n==== Diagnostics:", name, "====\n")

  res <- residuals(model)
  if (length(res) > 5000) res <- sample(res, 5000)  # shapiro.test limit

  print(shapiro.test(res))
  print(bptest(model))
  if (length(coef(model)) > 2) print(vif(model))  # VIF needs 2+ predictors

  cd <- cooks.distance(model)
  flagged <- which(cd > 4 / length(cd))
  cat("Cook's distance > 4/n:", length(flagged), "observations\n")
}

run_diagnostics(m1, "Model 1")
run_diagnostics(m2, "Model 2")
run_diagnostics(m3b, "Model 3b (log)")

# ------------------------------------------------------------
# 8. Descriptive fit on the original scale. Use evaluate.R for held-out scores.
# ------------------------------------------------------------
model_metrics <- function(model, y_true, log_response = FALSE) {
  y_hat <- fitted(model)
  if (log_response) y_hat <- exp(y_hat) * mean(exp(residuals(model)))
  error <- y_true - y_hat
  c(RMSE = sqrt(mean(error^2)), MAE = mean(abs(error)))
}
print(rbind(income = model_metrics(m1, df$PurchaseAmount),
            multiple = model_metrics(m2, df$PurchaseAmount),
            interaction = model_metrics(m3, df$PurchaseAmount),
            log_corrected = model_metrics(m3b, df$PurchaseAmount, TRUE)))
