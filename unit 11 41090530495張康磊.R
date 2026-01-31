# Simulated data
Sig <- H30 <- as.matrix(Matrix::Hilbert(30))   
p0  <- ncol(Sig)          # Number of variables
mu  <- round(rnorm(p0, 0.5, 1), 2)
N0  <- 500               # Number of samples      
           
set.seed(123)
Z0 <- mvtnorm::rmvnorm(N0, mu, Sig)     
colnames(Z0) <- paste0("g", 1:ncol(Z0))
N1 <- 50               
I1 <- 1:N1
Z1 <- Z0[I1, ]              # Training data         
I2 <- setdiff(1:N0, I1)
Z2 <- Z0[I2, ]              # Test data        
V1 <- colnames(Z1)             
T1 <- c("g1")               # Target variable
P0 <- setdiff(V1, T1)   # Predictors
 
# Training data
y1 <- Z1[, T1]          
X1 <- Z1[, P0] 
y1.c <- scale(y1, center = T, scale = F)
X1.c <- scale(X1, center = T, scale = F) 
 
# Test data
y2 <- Z2[, T1]          
X2 <- Z2[, P0]
###


1.
y1.c <- scale(y1, center = TRUE, scale = FALSE)
X1.c <- scale(X1, center = TRUE, scale = FALSE)

ld <- 0.5

n_features <- ncol(X1.c)
identity_matrix <- diag(n_features)
beta1 <- solve(t(X1.c) %*% X1.c + ld * identity_matrix) %*% t(X1.c) %*% y1.c

beta0 <- 0

list(beta0 = beta0, beta1 = as.vector(beta1))


2.
ld <- 0.5

beta1 <- solve(t(X1.c) %*% X1.c + ld * diag(ncol(X1.c))) %*% t(X1.c) %*% y1.c

y1_pred <- X1.c %*% beta1

training_error <- mean((y1.c - y1_pred)^2)

beta0 <- 0

list(beta0 = beta0, beta1 = as.vector(beta1), training_error = training_error)


3.
H <- X1.c %*% solve(t(X1.c) %*% X1.c + ld * diag(ncol(X1.c))) %*% t(X1.c)

DoF <- sum(diag(H))

DoF


4.
Ld <- seq(0.1, 50, 0.1) 
results <- data.frame(
  ld = Ld,
  beta0 = rep(NA, length(Ld)),
  s2 = rep(NA, length(Ld)),
  df_reg = rep(NA, length(Ld)),
  AIC = rep(NA, length(Ld)),
  GCV = rep(NA, length(Ld)),
  Cp = rep(NA, length(Ld)),
  test_error = rep(NA, length(Ld))
)

for (i in seq_along(Ld)) {
  ld <- Ld[i]
  
  beta1 <- solve(t(X1.c) %*% X1.c + ld * diag(ncol(X1.c))) %*% t(X1.c) %*% y1.c
  beta0 <- 0  
  
  y1_pred <- X1.c %*% beta1
  residuals <- y1.c - y1_pred
  
  H <- X1.c %*% solve(t(X1.c) %*% X1.c + ld * diag(ncol(X1.c))) %*% t(X1.c)
  df_reg <- sum(diag(H))
  s2 <- sum(residuals^2) / (nrow(X1.c) - df_reg)
  
  AIC <- nrow(X1.c) * log(s2) + 2 * df_reg
  
  GCV <- mean(residuals^2) / (1 - df_reg / nrow(X1.c))^2
  
  Cp <- mean(residuals^2) + 2 * df_reg * s2 / nrow(X1.c)
  
  y2_pred <- scale(X2, center = colMeans(X1), scale = apply(X1, 2, sd)) %*% beta1
  test_error <- mean((y2 - y2_pred)^2)
  
  results[i, ] <- c(ld, beta0, s2, df_reg, AIC, GCV, Cp, test_error)
}

head(results)


5.
ridge_path <- matrix(NA, nrow = length(Ld), ncol = ncol(X1.c))
colnames(ridge_path) <- colnames(X1)  
rownames(ridge_path) <- Ld

for (i in seq_along(Ld)) {
  ld <- Ld[i]
  ridge_path[i, ] <- solve(t(X1.c) %*% X1.c + ld * diag(ncol(X1.c))) %*% t(X1.c) %*% y1.c
}

matplot(Ld, ridge_path, type = "l", lty = 1, col = 1:ncol(X1.c), 
        xlab = "Penalty constant (lambda)", ylab = "Ridge coefficients", 
        main = "Ridge Regression Solution Path")
legend("topright", legend = colnames(X1), col = 1:ncol(X1.c), lty = 1, cex = 0.6)

