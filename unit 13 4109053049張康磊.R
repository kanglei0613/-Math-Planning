# Simulated data
# p0.1 Data generating model 
p0 <- 30
b0 <- 0
set.seed(123)
c1 <- sample(c(-1, 0, 1), size = p0, replace = TRUE)
c2 <- runif(p0, 2, 3)
b1 <- round(c1 * c2, 2)
names(b1) <- paste0("g", 1:p0)
b1.true <- b1
 
# p0.2 Simulated data set  
N0 <- 2000
set.seed(123)
X0 <- matrix(runif(N0 * p0, -3, 3), N0, p0)
colnames(X0) <- paste0("g", 1:p0)
y0 <- b0 + X0 %*% b1 
colnames(y0) <- "g0"
set.seed(123)
e0 <- rnorm(N0, 0, 0.05)
y0 <- y0 + e0
Z0 <- cbind(y0, X0)
 
# p0.3 Training and test datasets
N1 <- 20
set.seed(123)
I1 <- sample(1:N0, N1)
Z1 <- Z0[I1, ]
I2 <- setdiff(1:N0, I1)
Z2 <- Z0[I2, ]
 
# p0.4 The response (target) variables
V1 <- colnames(Z1)
T1 <- c("g0")
P0 <- setdiff(V1, T1)
 
# p0.5 Input-output datasets 
y1 <- Z1[, T1]
X1 <- Z1[, P0]
y1.c <- scale(y1, center = T, scale = F)
X1.c <- scale(X1, center = T, scale = F)
y2 <- Z2[, T1]
X2 <- Z2[, P0]
print(b1.true)
###

1.
lambda <- 0.1 
b1_ridge <- solve(t(X1.c) %*% X1.c + lambda * diag(ncol(X1.c))) %*% t(X1.c) %*% y1.c
print(b1_ridge)


2.
ld <- 1  
sh <- function(a, x0) {
  x1 <- (a / length(x0) * sum(1 / x0)) * x0
  return(x1)
}

lld <- lld0 <- sh(ld, rep(1, ncol(X1.c)))

AWRR <- function(X, y, lld) {
  D <- diag(lld, ncol(X))
  b1_awrr <- solve(t(X) %*% X + D) %*% t(X) %*% y
  return(b1_awrr)
}

b1_awrr <- AWRR(X1.c, y1.c, lld)

print(b1_awrr)

plot(1:length(b1.true), b1.true, type = "b", col = "blue", pch = 19,
     xlab = "Predictor Index", ylab = "Coefficient Value",
     main = "True vs Estimated Coefficients (AWRR)")
points(1:length(b1_awrr), b1_awrr, type = "b", col = "red", pch = 19)
legend("topright", legend = c("True b1", "Estimated b1"),
       col = c("blue", "red"), pch = 19)


3.
# 1. 
threshold <- 1e-4  
P1 <- which(abs(b1_awrr) > threshold)
selected_predictors <- colnames(X1.c)[P1]
print(selected_predictors)

# 2.
b1.s <- b1_awrr[P1]
print(b1.s)

# 3. 
lld.s <- lld[P1]
print(lld.s)

# 4. 
b0.s <- mean(y1) - colMeans(X1)[P1] %*% b1.s
print(b0.s)

# 5. 
threshold <- 1e-4  
P1 <- which(abs(b1_awrr) > threshold)
selected_predictors <- colnames(X1.c)[P1]
print(selected_predictors)

b1.s <- b1_awrr[P1]
lld.s <- lld[P1]

b0.s <- mean(y1) - as.numeric(colMeans(X1)[P1] %*% b1.s)
print(b0.s)

if (length(P1) > 0) {
  y1_pred <- X1.c[, P1, drop = FALSE] %*% b1.s + b0.s
} else {
  y1_pred <- rep(b0.s, length(y1.c))
}
print(y1_pred)

residuals <- as.numeric(y1.c - y1_pred)
s2 <- mean(residuals^2)
print(s2)


4.
D <- diag(lld.s, length(lld.s))

X1_selected <- X1.c[, P1, drop = FALSE]

H <- X1_selected %*% solve(t(X1_selected) %*% X1_selected + D) %*% t(X1_selected)

df <- sum(diag(H))
print(df)


5.
y1_pred <- X1_selected %*% b1.s + b0.s
residuals <- y1.c - y1_pred
s2 <- mean(residuals^2)

H <- X1_selected %*% solve(t(X1_selected) %*% X1_selected + D) %*% t(X1_selected)
df <- sum(diag(H))

n <- length(y1.c) 
AIC <- n * log(s2) + 2 * df
print(paste("AIC:", AIC))

GCV <- (n * s2) / (n - df)^2
print(paste("GCV:", GCV))



6.
y2_pred <- X2[, P1, drop = FALSE] %*% b1.s + b0.s

MSE <- mean((y2 - b0.s - X2[, P1, drop = FALSE] %*% b1.s)^2)
print(paste("Test MSE:", MSE))



