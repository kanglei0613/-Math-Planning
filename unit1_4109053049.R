# Data 
# install.packages("BiocManager")
# BiocManager::install("grndata")
library(grndata)          
D0 <- toy.data            # Gene expression data
Z0 <- D0[, c("G9", "G0")]
x0 <- Z0[, 2]              # x0 = data of input variable x = G0
y0 <- Z0[, 1]              # y0 = data of response variable y = G9

1.
rg <- range(x0)
print(rg)


2.
degree <- 5  

bf <- as.data.frame(sapply(0:degree, function(p) x0^p))

colnames(bf) <- paste0("x^", 0:degree)

print(bf)


3.
F0 <- as.matrix(bf)

print(F0)


4.
bb <- solve(t(F0) %*% F0) %*% t(F0) %*% y0

print(bb)

5.
fd <- function(x) {
  bf_x <- sapply(0:5, function(p) x^p)
  
  fitted_value <- sum(bb * bf_x)
  
  return(fitted_value)
}

print(fd(1.5))  


6.
pf <- function(x) {
  bf_x <- sapply(0:5, function(p) x^p)
  
  fitted_values <- bf_x %*% bb
  
  return(fitted_values)
}

print(pf(1.5))  

x_test <- seq(min(x0), max(x0), length.out = 100)
y_pred <- pf(x_test)

plot(x0, y0, col = "blue", pch = 16, main = "Polynomial Regression Fit", xlab = "x", ylab = "y")
lines(x_test, y_pred, col = "red", lwd = 2)


7.
x_test <- seq(min(x0), max(x0), length.out = 100)

y_pred <- pf(x_test)

plot(x0, y0, col = "blue", pch = 16, 
     main = "Polynomial Regression Fit",
     xlab = "x", ylab = "y")

lines(x_test, y_pred, col = "red", lwd = 2)

