#A. DATA LOADING, EXPLORING AND PREPARATION
#Goal: Clean the data, understand it, and inspect anything that could affect model validity.
#Step A1: Load data

# Installer si nécessaire (à faire une seule fois)
install.packages("readxl")

# Charger la librairie
library(readxl)

#Import Data
df <- read_excel("DAMO_520-Assignment 2 (1).xlsx",
                 sheet = "marketing_analytics_dataset_500") 

#Step A2: Inspect the data   # identify the dependent and independent variables
attach(df)
str(df)
summary(df)
head(df)
colSums(is.na(df))
colnames(df)

#Step A2b: Convert types

df$Gender   <- as.factor(df$Gender)
df$Region   <- as.factor(df$Region)
df$PromoUsed <- as.factor(df$PromoUsed)
df$Churn    <- as.factor(df$Churn)

#Choose the dependent variable Verification distribution
summary(df$PurchaseAmount)
summary(df$SatisfactionScore)
par(mfrow = c(1,2))

# Histogramme PurchaseAmount 
hist(df$PurchaseAmount, 
     probability = TRUE,
     main = "PurchaseAmount",
     col = "lightgray")

curve(dnorm(x,
            mean = mean(df$PurchaseAmount, na.rm = TRUE),
            sd = sd(df$PurchaseAmount, na.rm = TRUE)),
      col = "red",
      lwd = 2,
      add = TRUE)

# Histogramme SatisfactionScore
hist(df$SatisfactionScore, 
     probability = TRUE,
     main = "SatisfactionScore",
     col = "lightgray")

curve(dnorm(x,
            mean = mean(df$SatisfactionScore, na.rm = TRUE),
            sd = sd(df$SatisfactionScore, na.rm = TRUE)),
      col = "blue",
      lwd = 2,
      add = TRUE)

par(mfrow = c(1,1))

 # Comparer la variabilité

mean1 <- mean(PurchaseAmount)
mean1
sd1 <- sd(PurchaseAmount)
sd1
mean2 <- mean(SatisfactionScore)
mean2
sd2 <- sd(SatisfactionScore)
sd2
cv1 <- sd1/mean1
cv1
cv2 <- sd2/mean2
cv2

#CORELATION MATRIX

library(dplyr)
num_for_corr <- df %>% 
  select(PurchaseAmount, Income, PagesViewed, WebsiteVisits, TimeOnSite, Clicks, AdImpressions, EmailOpens, Age)
round(cor(num_for_corr, use="complete.obs"), 3)

#Multicollinearity Pre-Check ### Correlation among selected IVs ----

### Correlation among selected IVs ----

iv_subset <- df[, c("Income", "PagesViewed", "WebsiteVisits", "TimeOnSite")]

round(cor(iv_subset, use = "complete.obs"), 3)

#SCATTERPLOTS
plot(df$Income, df$PurchaseAmount)
plot(df$PagesViewed, df$PurchaseAmount)
plot(df$WebsiteVisits, df$PurchaseAmount)

# Boxplots (DV vs categorical IVs)

### D. Boxplots (DV vs categorical IVs) ----

# 1) PromoUsed
boxplot(PurchaseAmount ~ PromoUsed, data = df,
        main = "PurchaseAmount by PromoUsed",
        xlab = "PromoUsed (0=No, 1=Yes)", ylab = "PurchaseAmount")

# 2) Gender
boxplot(PurchaseAmount ~ Gender, data = df,
        main = "PurchaseAmount by Gender",
        xlab = "Gender", ylab = "PurchaseAmount")

# 3) Region
boxplot(PurchaseAmount ~ Region, data = df,
        main = "PurchaseAmount by Region",
        xlab = "Region", ylab = "PurchaseAmount")

# Outliers (EDA stage)
# Boxplot DV + key IVs

### E. Outliers (EDA stage) ----

# DV outliers
boxplot(df$PurchaseAmount, main = "Boxplot: PurchaseAmount (DV)", ylab = "PurchaseAmount")

# Key IV outliers (Income est crucial)
boxplot(df$Income, main = "Boxplot: Income (Key IV)", ylab = "Income")

# Optional: engagement variables
boxplot(df$PagesViewed, main = "Boxplot: PagesViewed", ylab = "PagesViewed")
boxplot(df$WebsiteVisits, main = "Boxplot: WebsiteVisits", ylab = "WebsiteVisits")

#dectect outlier

# Identify outliers using IQR rule (DV)
Q1 <- quantile(df$PurchaseAmount, 0.25, na.rm = TRUE)
Q3 <- quantile(df$PurchaseAmount, 0.75, na.rm = TRUE)
IQR_val <- Q3 - Q1
lower <- Q1 - 1.5 * IQR_val
upper <- Q3 + 1.5 * IQR_val

outlier_idx <- which(df$PurchaseAmount < lower | df$PurchaseAmount > upper)
length(outlier_idx)     # combien d'outliers
head(outlier_idx, 10)   # quelques index

# (Optionnel) voir quelques valeurs extrêmes
df[outlier_idx, c("PurchaseAmount","Income","PagesViewed","WebsiteVisits","PromoUsed")][1:10, ]


#STEP 2 – Model 1

### STEP 2 – Model 1 (Baseline) ----

m1 <- lm(PurchaseAmount ~ Income, data = df)

summary(m1)

confint(m1)


### STEP 2 – Model 2 (Multiple Regression) ----

df$PromoUsed <- as.factor(df$PromoUsed)

m2 <- lm(PurchaseAmount ~ Income + PagesViewed + WebsiteVisits + PromoUsed,
         data = df)
summary(m2)

confint(m2)

### Model comparison ----

summary(m1)$r.squared
summary(m2)$r.squared

summary(m1)$adj.r.squared
summary(m2)$adj.r.squared

#optionnel anova test
anova(m1, m2)

#MODEL 3 INTERACTIONS

m3 <- lm(PurchaseAmount ~ Income + PagesViewed + WebsiteVisits + 
           PromoUsed + PagesViewed:WebsiteVisits, data = df)

summary(m3)
AIC(m2, m3)

# --- Model 3b: Log transformation of DV ---
# (DV is strictly positive, so log() is safe)
m3b <- lm(log(PurchaseAmount) ~ Income + PagesViewed + WebsiteVisits + PromoUsed, data = df)

summary(m3b)

# Compare with Model 2 (same predictors, but DV not logged)
AIC(m2, m3b)
summary(m2)$adj.r.squared
summary(m3b)$adj.r.squared

# PART B – Diagnostics
# 1) Residuals vs Fitted (Linearity + equal variance)
par(mfrow = c(1,3))
plot(m1, which = 1, main = "Model 1")
plot(m2, which = 1, main = "Model 2")
plot(m3b, which = 1, main = "Model 3 (log)")
par(mfrow = c(1,1))

# 2) QQ plot (Normality of residuals)
par(mfrow = c(1,3))
plot(m1, which = 2, main = "Model 1")
plot(m2, which = 2, main = "Model 2")
plot(m3b, which = 2, main = "Model 3 (log)")
par(mfrow = c(1,1))

# 3) Cook’s distance (Influential points)
par(mfrow = c(1,3))
plot(m1, which = 4, main = "Model 1")
plot(m2, which = 4, main = "Model 2")
plot(m3b, which = 4, main = "Model 3 (log)")
par(mfrow = c(1,1))

# B) Tests statistiques (Shapiro, Breusch-Pagan) + VIF (colinéarité)
library(lmtest)  # bptest
library(car)     # vif

# Fonction “one-shot” pour sortir tous les tests d’un modèle
run_diagnostics <- function(model, name = "model") {
  cat("\n========================\n")
  cat("Diagnostics for:", name, "\n")
  cat("========================\n")
  
  # Shapiro: si dataset est grand, on prend un échantillon
  res <- residuals(model)
  if (length(res) > 5000) res <- sample(res, 5000)
  
  cat("\nShapiro-Wilk normality test:\n")
  print(shapiro.test(res))
  
  cat("\nBreusch-Pagan (heteroskedasticity) test:\n")
  print(bptest(model))
  
  cat("\nVIF (multicollinearity):\n")
  print(vif(model))
  
  # Cook's distance summary
  cd <- cooks.distance(model)
  n <- length(cd)
  flag <- which(cd > (4/n))
  cat("\nCook's distance: # flagged using 4/n =", length(flag), "\n")
  if (length(flag) > 0) {
    cat("Top flagged indices (first 10):", paste(head(flag, 10), collapse = ", "), "\n")
  }
}

run_diagnostics(m1, "Model 1 (PurchaseAmount ~ Income)")
run_diagnostics(m2, "Model 2 (+ PagesViewed + WebsiteVisits + PromoUsed)")
run_diagnostics(m3, "Model 3 (log(PurchaseAmount) ~ predictors)")

#Comparaison modèle avec RMSE / MAE / MSE
model_metrics <- function(model, y_true) {
  y_hat <- predict(model)
  mse <- mean((y_true - y_hat)^2)
  rmse <- sqrt(mse)
  mae <- mean(abs(y_true - y_hat))
  c(MSE = mse, RMSE = rmse, MAE = mae)
}

# Pour m1 et m2 (DV brute)
metrics_m1 <- model_metrics(m1, df$PurchaseAmount)
metrics_m2 <- model_metrics(m2, df$PurchaseAmount)

# Pour m3 (DV log): métriques sur l'échelle log
metrics_m3_log <- model_metrics(m3, log(df$PurchaseAmount))

metrics_m1
metrics_m2
metrics_m3_log

