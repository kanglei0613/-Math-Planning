library(fda)
library(grndata)        
library(dplyr)
  
 
# Data
Z0 <- toy.data[, c("G9", "G0")]
Z1 <- slice(Z0, 1:32)
Z2 <- slice(Z0, -(1:32))
# Training data:
x1 <- Z1$G0; y1 <- Z1$G9 
# Test data:
x2 <- Z2$G0; y2 <- Z2$G9 
 
# Complete the following steps to fit an
# optimal smoothing spline (ss) to (x1, y1)
# and test its accuracy on (x2, y2).


1.
rg <- c(0.2, 1.1)

m1 <- 4

bp <- sort(unique(c(x1, x2)))

if (min(c(x1, x2)) < rg[1] | max(c(x1, x2)) > rg[2]) {
  warning("Some data points fall outside the specified range!")
}

bf <- create.bspline.basis(rangeval = rg, breaks = bp, norder = m1)

print(bf)



2.
F1 <- eval.basis(x1, bf)
F1



3.
L1 <- int2Lfd(2)

K1 <- bsplinepen(bf, L1)

print(K1)



4.
Ld <- 5^seq(-10, 0, 0.1)

n <- length(y1)
GCV <- numeric(length(Ld))

for (i in seq_along(Ld)) {
  lambda <- Ld[i]
  C <- solve(t(F1) %*% F1 + lambda * K1, t(F1) %*% y1)
  
  fitted <- F1 %*% C
  S <- F1 %*% solve(t(F1) %*% F1 + lambda * K1) %*% t(F1)
  tr_S <- sum(diag(S))
  
  GCV[i] <- sum((y1 - fitted)^2) / ((1 - tr_S / n)^2)
}

ld.s <- Ld[which.min(GCV)]
print(paste("最佳 lambda (ld.s):", ld.s))

plot(log(Ld), GCV, type = "l", main = "GCV Curve", xlab = "log(lambda)", ylab = "GCV")
abline(v = log(ld.s), col = "red", lty = 2)


5.
# Compute the coefficients bb.ss using the optimal lambda
# 使用 QR 分解來計算係數
qr_decomp <- qr(t(F1) %*% F1 + ld.s * K1)
bb.ss <- solve(qr_decomp, t(F1) %*% y1)

# 查看係數
print(bb.ss)



6.
# 設置範圍
rg <- c(0.2, 1.1)  # B-spline 基底的範圍

# 設置基底的個數 (m1 是基底的數量)
m1 <- 4

# 創建 B-spline 基底
bf <- create.bspline.basis(rangeval = rg, nbasis = m1)

# Step 1: Create fd object
ss <- fd(coef = bb.ss, basisobj = bf)

# Step 2: Create prediction function
f1.ss <- function(x) {
  eval.fd(x, ss)
}

7.
# 7. Plot the fitted smoothing spline
plot(ss, ylim = c(0.75, 1), main = "Fitted Smoothing Spline")
points(x1, y1, col = 2, pch = 20, cex = 2)   # Training data (red)
points(x2, y2, col = 4, pch = 20, cex = 1.5) # Test data (blue)

# Compute predicted y for training data
py1 <- f1.ss(x1)
train_mse <- mean((py1 - y1)^2)
cat("Training MSE:", train_mse, "\n")

# Compute predicted y for test data
py2 <- f1.ss(x2)
test_mse <- mean((py2 - y2)^2)
cat("Test MSE:", test_mse, "\n")

