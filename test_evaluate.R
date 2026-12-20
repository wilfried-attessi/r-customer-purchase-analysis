source("evaluate.R")
set.seed(19)
n <- 250
x <- data.frame(CustomerID=seq_len(n), Income=runif(n,20000,80000),
                PagesViewed=sample(1:15,n,TRUE), WebsiteVisits=sample(1:8,n,TRUE),
                PromoUsed=sample(0:1,n,TRUE))
x$PurchaseAmount <- with(x,20 + Income*0.0001 + PagesViewed*2 +
                          WebsiteVisits*3 + PromoUsed*15 + rnorm(n))
result <- evaluate(x)
stopifnot(identical(result,evaluate(x)),all(result[,"n"]==50),
          result["multiple","RMSE"] < result["mean_only","RMSE"],
          result["log_corrected","RMSE"] < result["mean_only","RMSE"])
bad <- rbind(x,x[1,])
stopifnot(inherits(try(evaluate(bad),silent=TRUE),"try-error"))
x$PurchaseAmount[1] <- 0
stopifnot(inherits(try(evaluate(x),silent=TRUE),"try-error"))
cat("PASS: split, reproducibility, scale, IDs and positive target\n")
