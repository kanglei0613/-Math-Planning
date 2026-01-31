library(tidyverse)
library(dplyr)
library(caret)

### Data
# Simulate a (N0 x p0) data matrix
N0 <- 10^5
p0 <- 8
set.seed(123)
X0 <- data.frame(
 matrix(runif(N0 * p0, -3, 3), N0, p0)
)
 
# T = target variable = (X0_1 + X0_2)^3
Z0 <- X0 |>
mutate(T = rowSums(X0[, 1:2]^3)) ###
# quantile(Z0$T)
 
# L = Discrete target variable 
# Number of intervals
n1 <- 5
# Break points including endpoints
bk <- quantile(
 Z0$T,  
 probs = seq(0, 1, length = n1+1)
)
bk[c(1, n1+1)] <- c(-Inf, Inf)
Z0 <- Z0 |>
mutate(L = 
 cut(!!sym("T"), 
     breaks = bk, 
     labels = paste0("L", 1:n1)
 )
) |> 
na.omit() 
# dim(Z0)
 
# Separate training and test data sets
set.seed(123)
J <- caret::createDataPartition(
 y     = Z0$L,           
 p     = 0.01,                   ###
 times = 1
)[[1]]      
Z1 <- Z0 |> dplyr::slice(J)    
Z2 <- Z0 |> dplyr::slice(-J)   

# Predictor and target variable datasets
X1 <- Z1 |> dplyr::select(-c(T,L))    
c1 <- Z1 |> pull(L)
X2 <- Z2 |> dplyr::select(-c(T,L))  
c2 <- Z2 |> pull(L)
# dim(X1); dim(X2); levels(c1)
 
 
### Questions:

# Apply caret::train() with method 
# "rf" to (X1, c1) to build 
# classification random forest
# (RF) of L on P. [p8-p14 of r code
# 8. random forest.R]
 
# Change the parameter "maxnodes" 
# of caret::train() in p9 and p12 
# from ncol(X1) = 8 to to a higher 
# number 30 


1.
library(caret)
set.seed(123)

ctrl <- trainControl(method = "cv", number = 10)
res.rf.c <- train(
  x = X1, y = c1,
  method = "rf",
  trControl = ctrl,
  tuneGrid = expand.grid(mtry = floor(sqrt(ncol(X1)))), # typical choice
  nodesize = 1,
  maxnodes = 30
)
acc.cv.c <- max(res.rf.c$results$Accuracy)
acc.cv.c


2.
importance <- varImp(res.rf.c)
top_vars <- rownames(importance$importance)[order(-importance$importance$Overall)][1:2]
top_vars



3.
pc1 <- predict(res.rf.c, newdata = X1)
res.cM.1 <- confusionMatrix(pc1, c1)
acc.train <- res.cM.1$overall["Accuracy"]

pc2 <- predict(res.rf.c, newdata = X2)
res.cM.2 <- confusionMatrix(pc2, c2)
acc.test <- res.cM.2$overall["Accuracy"]

acc.train
acc.test



4.
windows(h = 8, w = 16)
par(mfcol = c(1, 2))

plot(X2[, 1:2], col = as.numeric(c2)+1, pch = 20,
     main = "True classification regions\nred = L1, green = L2, blue = L3, light blue = L4, purple = L5")

plot(X2[, 1:2], col = as.numeric(pc2)+1, pch = 20,
     main = "Predicted classification regions\nred = L1, green = L2, blue = L3, light blue = L4, purple = L5")
