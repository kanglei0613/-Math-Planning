library(tidyverse)
library(dplyr)
library(caret)
library(grndata)
 
rm(list = ls())
###
 
## Data
D0 <- gnw2000.data[1:100, ] |> log()
T <- "YGL035C"  
P <- c("YDR040C", "YHR092C")
Z0 <- D0 |>
dplyr::select(all_of(c(T, P))) |> 
mutate(
 L = cut(x      = !!sym(T), 
         breaks = c(-1.5, -0.3, 0), 
         labels = paste0("L", 1:2)
        )
)
Z0$YGL035C[83]
Z0$L <- factor(Z0$L, order = TRUE)
# table(Z0$L)
set.seed(123)
J <- caret::createDataPartition(
 Z0$L, p = 0.5, times = 2)[[1]]    ### 
Z1 <- Z0 |> slice(J)    
Z2 <- Z0 |> slice(-J)   
# Predictor datasets
X1 <- Z1 |> dplyr::select(all_of(P))    
X2 <- Z2 |> dplyr::select(all_of(P))  
# dim(X1); class(X1)
# Traget variable data vectors
c1 <- Z1 |> pull(L)
c2 <- Z2 |> pull(L) 

###

# Modeling the dependence of L on P 
# by additive model (AM) using r 
# package caret


1.
class_freq <- table(c1)

inv_class_freq <- 1 / class_freq

norm_weights <- inv_class_freq / sum(inv_class_freq)

sw1 <- norm_weights[as.character(c1)]

head(sw1)


2.
library(mgcv)  

fit1 <- caret::train(
  x = X1,
  y = c1,
  method = "gam",
  weights = sw1,
  trControl = trainControl(method = "none") 
)

summary(fit1$finalModel)


3.
ctrl <- trainControl(method = "cv", number = 10)

fit2 <- caret::train(
  x = X1,
  y = c1,
  method = "gam",
  weights = sw1,
  trControl = ctrl
)

Pa.c.0 <- fit2$results

pa.c.0 <- fit2$bestTune

acc.c.0 <- max(fit2$results$Accuracy)

Pa.c.0
pa.c.0
acc.c.0


4.
Pa.c <- expand.grid(
  select = pa.c.0$select,
  method = pa.c.0$method
)


ctrl <- trainControl(method = "cv", number = 10)

fit3 <- caret::train(
  x = X1,
  y = c1,
  method = "gam",
  weights = sw1,
  trControl = ctrl,
  tuneGrid = Pa.c  # 使用自訂參數 grid Pa.c
)


5.
fit.c <- fit3$finalModel

windows(h = 8, w = 16)

par(mfcol = c(1, 2))  # 1 列 2 圖
plot(fit.c, residuals = TRUE, se = TRUE)


6.
pa.c <- as.list(fit.c$tuneValue)

res.c <- fit3$results

acc.cv.c <- res.c |> 
  filter(select == pa.c$select, method == pa.c$method) |> 
  select(Accuracy)

acc.cv.c


7.
table(train_preds, c1)
table(test_preds, c2)

levels(train_preds)
levels(test_preds)

train_preds <- factor(train_preds, levels = levels(c1))
test_preds <- factor(test_preds, levels = levels(c1))

sum(is.na(train_preds))
sum(is.na(c1))
sum(is.na(test_preds))
sum(is.na(c2))

train_conf_matrix <- confusionMatrix(train_preds, c1)
train_acc <- train_conf_matrix$overall["Accuracy"]

test_conf_matrix <- confusionMatrix(test_preds, c2)
test_acc <- test_conf_matrix$overall["Accuracy"]

train_acc
test_acc


