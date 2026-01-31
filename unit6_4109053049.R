library(tidyverse)
library(dplyr)
library(caret)
library(fda)   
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

## Data wrangling: 
# Extract data of T, P from D0 to obtain Z0. 
Z0 <- D0 |> dplyr::select(all_of(c(T, P)))
 
# Split Z0 into training and testing
# data frames Z1 and Z2, where Z1 contains
# 50% of samples from Z0:
set.seed(123)
J <- caret::createDataPartition(
 1:nrow(Z0), 
 p = 0.5,          ### 
 times = 2)[[1]]    
Z1 <- Z0 |> slice(J)    
Z2 <- Z0 |> slice(-J)   
 
# Extract the data frames Y1, X1 of 
# variables T, P from Z1, and Y2, X2 from
# Z2, respectively.
Y1 <- Z1 |> dplyr::select(T)    
X1 <- Z1 |> dplyr::select(P)    
Y2 <- Z2 |> dplyr::select(T)  
X2 <- Z2 |> dplyr::select(P)  

## Data preprocessing: compute X1.cs, X2.cs,
# Y1.c, Y2.c as well as y1, y2, y1.c, y2.c.
proc.X <- X1 |> 
caret::preProcess(
 method = c("center", "scale"))
X1.cs <- proc.X |> predict(X1) 
X2.cs <- proc.X |> predict(X2)
 
proc.y <- Y1 |> 
caret::preProcess(
 method = c("center"))
Y1.c <- predict(proc.y, Y1) 
y1.c <- Y1.c |> pull(T)
Y2.c <- predict(proc.y, Y2) 
y2.c <- Y2.c |> pull(T)
 
y1 <- Y1 |> pull(T)
y2 <- Y2 |> pull(T)
###

# Modeling the dependence of T on P by additive model (AM) 


1.
a0 <- mean(y1)
a0


2.
# 初始化
X <- X1.cs
y <- y1.c
n <- nrow(X)
p <- ncol(X)
F <- matrix(0, n, p)  # 存每個 f_j 的估計值
f.old <- F
tol <- 1e-4
max.iter <- 100
iter <- 1

repeat {
  for (j in 1:p) {
    # 計算殘差（減去其他變數的影響）
    rj <- y - rowSums(F[, -j, drop = FALSE])
    # 平滑擬合 rj 與 x_j 的關係
    fit <- smooth.spline(X[[j]], rj)
    # 預測這個變數在各樣本點的平滑值
    F[, j] <- predict(fit, X[[j]])$y
    # 確保 f_j 的均值為 0（符合加法模型假設）
    F[, j] <- F[, j] - mean(F[, j])
  }
  
  # 檢查收斂
  if (mean(abs(F - f.old)) < tol || iter >= max.iter) break
  f.old <- F
  iter <- iter + 1
}

# Predictor 名稱
var.names <- colnames(X)

# 畫圖：每個變數一張圖
par(mfrow = c(3, 3))  # 排列為 3x3 的小圖格
for (j in 1:p) {
  xj <- X[[j]]
  fj <- F[, j]
  ord <- order(xj)
  
  plot(xj, fj, main = var.names[j],
       xlab = var.names[j], ylab = expression(f(x)),
       pch = 16, col = "gray")
  lines(xj[ord], fj[ord], col = "blue", lwd = 2)
  abline(h = 0, lty = 2, col = "red")
}
par(mfrow = c(1, 1))  # 重設圖形排版


3.
Ss <- list()
for (j in 1:p) {
  rj <- y - rowSums(F[, -j, drop = FALSE])
  fit <- smooth.spline(X[[j]], rj)
  Ss[[j]] <- fit
}
names(Ss) <- colnames(X)
windows(h = 8, w = 16)   # 如果在 RStudio 或 macOS 用 quartz()
par(mfcol = c(2, 4))     # 每頁 2x4 排列

for (k1 in 1:length(Ss)) {
  plot(Ss[[k1]], 
       ylim = c(-2, 2), 
       col = 2, 
       xlab = names(Ss)[k1], 
       ylab = T, 
       main = paste0("f(", names(Ss)[k1], ")"))
  abline(h = 0, lty = 2, col = "gray")
}


4.
f.am.ss <- function(Xnew, Ss) {
  n <- nrow(Xnew)
  p <- length(Ss)
  Fhat <- matrix(0, n, p)
  
  for (j in 1:p) {
    xj <- Xnew[[j]]
    pred <- predict(Ss[[j]], xj)$y
    # 去平均，因為每個 f_j 應該是 zero-centered
    Fhat[, j] <- pred - mean(pred)
  }
  rowSums(Fhat)
}
py1.c <- f.am.ss(X1.cs, Ss)                   # AM 對訓練資料的預測（中心化後）
err.tr <- mean((y1.c - py1.c)^2)              # MSE 訓練誤差
err.tr
py2.c <- f.am.ss(X2.cs, Ss)                   # AM 對測試資料的預測（中心化後）
err.te <- mean((y2.c - py2.c)^2)              # MSE 測試誤差
err.te

