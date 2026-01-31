# install.packages("BiocManager")
# BiocManager::install("grndata")
library(grndata)                 
# data(package = "grndata")  
              
# Yeast gene expression data 
gnw2000.data <- as.matrix(gnw2000.data)
dim(gnw2000.data)
N0 <- 50
p0 <- 31
Z0 <- gnw2000.data[1:N0, 1:p0]
 
set.seed(123)
I1 <- sample(1:N0, N0/2)
Z1 <- Z0[I1, 1:p0]      # Training data                
I2 <- setdiff(1:N0, I1)
Z2 <- Z0[I2, 1:p0]      # Test data  
 
T1 <- colnames(Z1)[1]                # Target variable
P0 <- setdiff(colnames(Z1), T1)  # Predictor variables    
P1 <- P0[c(1:5, 25:30)] 
T1; P1 
 
X1 <- Z1[, P1]                        
y1 <- Z1[, T1]
X1.c <- scale(X1, center = TRUE, scale = FALSE)                        
y1.c <- scale(y1, center = TRUE, scale = FALSE)


#1
X1 <- as.matrix(X1)        
y1 <- as.numeric(y1)       

b_hat <- solve(t(X1) %*% X1) %*% t(X1) %*% y1 
b0_hat <- mean(y1) - colMeans(X1) %*% b_hat   

residuals <- y1 - (X1 %*% b_hat + as.numeric(b0_hat)) 
sigma2_hat <- sum(residuals^2) / (length(y1) - ncol(X1) - 1) 

list(
  b0 = b0_hat,
  b = b_hat,
  sigma2 = sigma2_hat
)


#2
RSS <- sum(residuals^2) 

n <- length(y1)
log_likelihood <- -n/2 * log(2 * pi) - n/2 * log(sigma2_hat) - RSS / (2 * sigma2_hat)

log_likelihood


#3
X1 <- as.matrix(X1)

H1 <- X1 %*% solve(t(X1) %*% X1) %*% t(X1)

list(
  H1 = H1,
  is_symmetric = is_symmetric,
  is_idempotent = is_idempotent
)


#4
df.reg <- sum(diag(H1))

df.reg


#6
n <- length(y1)        
df.reg <- sum(diag(H1)) 

RSS <- sum(residuals^2)

AIC <- n * log(RSS / n) + 2 * df.reg

GCV <- RSS / ((n - df.reg)^2 / n)

list(
  AIC = AIC,
  GCV = GCV
)


#7
RSS_NULL <- sum(y1.c^2)

n <- length(y1.c)

df.reg_NULL <- 0

AIC_NULL <- n * log(RSS_NULL / n)

GCV_NULL <- RSS_NULL / n

list(
  AIC_NULL = AIC_NULL,
  GCV_NULL = GCV_NULL
)






