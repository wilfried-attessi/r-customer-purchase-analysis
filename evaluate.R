# Evaluate every candidate on the same held-out customers, in purchase units.
evaluate <- function(df, seed = 620) {
  fields <- c("Income","PagesViewed","WebsiteVisits","PromoUsed","PurchaseAmount")
  stopifnot(all(fields %in% names(df)), nrow(df) >= 50, all(complete.cases(df[fields])),
            all(df$PurchaseAmount > 0))
  if ("CustomerID" %in% names(df)) stopifnot(!anyDuplicated(df$CustomerID))
  df$PromoUsed <- factor(df$PromoUsed)
  set.seed(seed)
  train_rows <- sample.int(nrow(df),floor(0.8*nrow(df)))
  train <- df[train_rows,]
  test <- df[-train_rows,]
  if (any(!test$PromoUsed %in% train$PromoUsed)) stop("Unseen promo level")
  base <- lm(PurchaseAmount ~ Income, train)
  full <- lm(PurchaseAmount ~ Income + PagesViewed + WebsiteVisits + PromoUsed, train)
  interaction <- update(full, . ~ . + PagesViewed:WebsiteVisits)
  log_fit <- update(full, log(PurchaseAmount) ~ .)
  # Estimate the retransformation correction using training residuals only.
  smear <- mean(exp(residuals(log_fit)))
  predictions <- list(
    mean_only = rep(mean(train$PurchaseAmount),nrow(test)),
    income = predict(base,test),
    multiple = predict(full,test),
    interaction = predict(interaction,test),
    log_corrected = exp(predict(log_fit,test))*smear
  )
  scores <- t(vapply(predictions, function(pred) {
    error <- test$PurchaseAmount - pred
    c(RMSE = sqrt(mean(error^2)), MAE = mean(abs(error)), n = length(error))
  }, numeric(3)))
  stopifnot(all(is.finite(scores)))
  scores
}

if (sys.nframe() == 0L) {
  args <- commandArgs(trailingOnly=TRUE)
  file <- if(length(args)) args[1] else "data/marketing_analytics.xlsx"
  data <- readxl::read_excel(file, sheet="marketing_analytics_dataset_500")
  print(round(evaluate(data),3))
}
