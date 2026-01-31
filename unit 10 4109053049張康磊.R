# Data
# install.packages("BiocManager")
# BiocManager::install("grndata")
library(grndata)                 
data(toy.data)                  
toy.data <- as.matrix(toy.data)
N0 <- nrow(toy.data)
p0 <- 40
 
set.seed(123)
I1 <- sample(1:N0, N0/2)
Z1 <- toy.data[I1, 1:p0]  # Training data                
I2 <- setdiff(1:N0, I1)
Z2 <- toy.data[I2, 1:p0]  # Test data  
 
T1 <- c("G9")                 # Target variable
P0 <- setdiff(colnames(Z1), T1)   # Potential predictor variables          
X1 <- Z1[, P0]
y1 <- Z1[, T1]
X2 <- Z2[, P0]
y2 <- Z2[, T1]

# Forward stepwise regression of y ("G9") using GCV to select
# the predictor variables:
 
# Centering the training data
X1.c <- scale(X1, center = T, scale = F)
y1.c <- scale(y1, center = T, scale = F)


#1
rss_0 <- sum(y1.c^2)

n <- length(y1.c)

df_0 <- 1

gcv_0 <- rss_0 / (n - df_0)^2

gcv_0


#2
J1 <- c()          
J2 <- colnames(X1) 
np.max <- min(10, length(J2))  
J1
J2
np.max


#3
J1 <- c()          
J2 <- colnames(X1)  
np.max <- min(10, length(J2))  
gcv_scores <- numeric()        


compute_gcv <- function(X, y, selected_vars) {
  if (length(selected_vars) == 0) {
    
    rss <- sum(y^2)
    df <- 1
  } else {
    
    X_subset <- X[, selected_vars, drop = FALSE]
    fit <- lm(y ~ X_subset)
    rss <- sum(residuals(fit)^2)
    df <- length(selected_vars) + 1
  }
  n <- length(y)
  gcv <- rss / (n - df)^2
  return(gcv)
}


for (step in 1:np.max) {
  gcv_best <- Inf
  best_var <- NULL
  
  
  for (var in J2) {
    gcv <- compute_gcv(X1.c, y1.c, c(J1, var))
    if (gcv < gcv_best) {
      gcv_best <- gcv
      best_var <- var
    }
  }
  
  
  if (!is.null(best_var)) {
    J1 <- c(J1, best_var)        
    J2 <- setdiff(J2, best_var)   
    gcv_scores <- c(gcv_scores, gcv_best)  
  } else {
    break  
  }
}

J1 
P1 <- J1  
gcv_scores  


#4
X1_selected <- X1.c[, P1, drop = FALSE]

X1_selected <- cbind(Intercept = 1, X1_selected)

ols_fit <- lm(y1.c ~ X1_selected - 1)  # "-1" to prevent adding another intercept
b_estimates <- coef(ols_fit)

b0 <- b_estimates["Intercept"]
b1 <- b_estimates[-1]

b0  
b1  


#5
missing_predictors <- setdiff(P1, colnames(X2))
if (length(missing_predictors) > 0) {
  stop(paste("Missing predictors in X2:", paste(missing_predictors, collapse = ", ")))
}

if (any(is.na(X2))) {
  stop("NA values found in X2.")
}

if (length(b1) != length(P1)) {
  stop("Mismatch between b1 and selected predictors.")
}

X2_centered <- scale(X2, center = colMeans(X1), scale = FALSE)
X2_selected <- X2_centered[, P1, drop = FALSE]
py2 <- b0 + X2_selected %*% b1
err.te <- mean((y2 - py2)^2)

list(py2 = py2, err.te = err.te)
 


