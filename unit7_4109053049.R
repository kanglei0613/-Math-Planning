library(tidyverse)
library(dplyr)
library(caret)
library(grndata)
 
rm(list = ls())
###
 
## Data
D0 <- gnw2000.data[1:500, ] |> log()
T <- "YGL035C"          # Target variable 
P <- c("YDR040C", "YHR092C", 
 "YDL246C", "YPL248C", 
 "YOL156W", "YJL219W", 
 "YKL109W", "YOL157C")  # Predictor variables

# Extract data of T, P from D0 to
# obtain Z0. 
Z0 <- D0 |>
dplyr::select(all_of(c(T, P)))
dim(Z0) 
 
# Split Z0 into training and testing
# data frames Z1 and Z2, where Z1 contains
# 50% of samples from Z0:
set.seed(123)
J <- caret::createDataPartition(
 1:nrow(Z0), 
 p     = 0.5,          ### 
 times = 2)[[1]]    
Z1 <- Z0 |> slice(J)    
Z2 <- Z0 |> slice(-J)   
 
# Extract the data frames y1, X1 of 
# variables T, P from Z1, and y2, X2 from
# Z2, respectively.
y1 <- Z1 |> pull(T)
X1 <- Z1 |> dplyr::select(P)    
y2 <- Z2 |> pull(T)
X2 <- Z2 |> dplyr::select(P)  
###

1.
model_gam <- caret::train(
  x = X1,
  y = y1,
  method = "gam",
  trControl = trainControl(method = "none")
)

summary(model_gam)


2.
model_gam$results


3.
pa.r.0 <- model_gam$bestTune
print(pa.r.0)


4.
model_gam_tuned <- caret::train(
  x = X1,
  y = y1,
  method = "gam",
  tuneGrid = pa.r.0,  
  trControl = trainControl(method = "none")  
)

summary(model_gam_tuned)


5.
fit.r <- model_gam_tuned$finalModel

windows(h = 16, w = 16)    
par(mfcol = c(3, 3))        

plot(fit.r, se = TRUE, rug = TRUE)


6.
rmse.cv.r <- model_gam$results$RMSE[
  which.min(model_gam$results$RMSE)
]

print(rmse.cv.r)


7.
y1.pred <- predict(model_gam_tuned, newdata = X1)

y2.pred <- predict(model_gam_tuned, newdata = X2)

rmse.1.r <- caret::RMSE(pred = y1.pred, obs = y1)  # training error
rmse.2.r <- caret::RMSE(pred = y2.pred, obs = y2)  # testing error

cat("Training RMSE (rmse.1.r):", rmse.1.r, "\n")
cat("Testing  RMSE (rmse.2.r):", rmse.2.r, "\n")
