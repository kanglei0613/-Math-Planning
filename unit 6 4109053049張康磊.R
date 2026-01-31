library(MASS)
library(ggplot2)
rm(list=ls())
install.packages("mvtnorm")
library(mvtnorm)
library(Matrix)
BiocManager::install("grndata")
library(grndata)   

# Simulated RNA data set
N0 <- 64                        
p0 <- 6                         
Da <- toy.data[1:N0, 1:p0]          
Z0 <- as.matrix(Da)    
 
# Split Z0 into Z1, Z2
N1 <- 20 
I1 <- 1:N1
Z1 <- Z0[I1,  ]           # Training data matrix
Z2 <- Z0[-I1, ]           # Test data matrix
 
# Specify the target variables and the predictor variables 
colnames(Z0)           # All variables
T1 <- c("G0", "G1")   # Target variables
P1 <- c("G2", "G3")   # Predictors
 

#1
Y1 <- Z1[, T1]
X1 <- Z1[, P1] 
N1 <- nrow(X1)
p1 <- ncol(X1)
q1 <- ncol(Y1)


#2
rss_function <- function(b0, B1, Y, X) {
  N <- nrow(X)
  
  Y_pred <- b0 + X %*% B1
  
  residuals <- Y - Y_pred
  
  rss <- sum(rowSums(residuals^2))
  
  return(rss)
}
b0 <- 0          
B1 <- matrix(0, nrow = ncol(X1), ncol = ncol(Y1))  

rss_value <- rss_function(b0, B1, Y1, X1)
print(paste("RSS Function:", rss_value))


#3
rss_function <- function(beta, Y, X) {
  b0 <- beta[1] 
  B1 <- matrix(beta[-1], ncol = ncol(Y)) 
  Y_pred <- b0 + X %*% B1
  
  residuals <- Y - Y_pred
  
  rss <- sum(rowSums(residuals^2))
  
  return(rss)
}

initial_beta <- c(0, rep(0, ncol(X1) * ncol(Y1)))
rss_value <- rss_function(initial_beta, Y1, X1)

opt_result <- optim(initial_beta, rss_function, Y = Y1, X = X1)

optimal_beta <- opt_result$par
print(optimal_beta)

optimal_rss <- opt_result$value
print(paste("Optimized RSS:", optimal_rss))


#4
X1_with_intercept <- cbind(1, X1)  

model <- lm(Y1 ~ X1_with_intercept - 1)  

bB.ols <- coef(model)
print(paste("OLS Estimates (bB.ols):", paste(bB.ols, collapse = ", ")))


#5
X1_with_intercept <- cbind(1, X1)  

model <- lm(Y1 ~ X1_with_intercept - 1)  

bB.lm <- coef(model)
print(paste("OLS Estimates (bB.lm):", paste(bB.lm, collapse = ", ")))


#6


