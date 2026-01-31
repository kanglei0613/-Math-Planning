library(MASS)
library(ggplot2)
rm(list=ls())
install.packages("mvtnorm")
library(mvtnorm)
library(Matrix)
BiocManager::install("grndata")
library(grndata) 

H3  <- as.matrix(Matrix::Hilbert(3))
H7  <- as.matrix(Matrix::Hilbert(7))  
Sig <- as.matrix(Matrix::bdiag(H3, H7))
p0  <- ncol(Sig)             
set.seed(123)
mu  <- round(rnorm(p0, 0.5, 1), 2)
N0  <- 100          
set.seed(123)
Z0  <- mvtnorm::rmvnorm(N0, mu, Sig)     
colnames(Z0) <- paste0("g", 1:p0)
set.seed(123)
I1 <- sample(1:N0, N0/2)
Z1 <- Z0[I1, ]                 
N1 <- nrow(Z1)
I2 <- setdiff(1:N0, I1)
Z2 <- Z0[I2, ]                 
N2 <- nrow(Z2)
V1 <- colnames(Z0)             
T1 <- c("g1")         # Target variable
P0 <- setdiff(V1, T1) # The other variables


#1
correlations <- sapply(P0, function(var) cor(Z0[, T1], Z0[, var]))

sorted_corrs <- correlations[order(abs(correlations), decreasing = TRUE)]

barplot(
  sorted_corrs, 
  main = "Correlations with g1 (Target Variable)", 
  xlab = "Variables", 
  ylab = "Correlation Coefficient (Rho)", 
  col = "skyblue", 
  las = 2, 
  ylim = c(-1, 1)
)
abline(h = 0, col = "black", lty = 2)


#2
P1<-c("g2","g4","g6")
X_train <- Z1[, P1]
y_train <- Z1[, T1]

model <- lm(y_train ~ ., data = as.data.frame(X_train))

y_pred <- predict(model, newdata = as.data.frame(X_train))

training_error <- mean((y_train - y_pred)^2)

summary(model)
cat("Training Error (MSE):", training_error, "\n")


#3
X_test <- Z2[, P1]
y_test <- Z2[, T1]

y_test_pred <- predict(model, newdata = as.data.frame(X_test))

test_error <- mean((y_test - y_test_pred)^2)

cat("Test Error (MSE):", test_error, "\n")


#4
generate_subsets <- function(predictors, max_size) {
  subsets <- list()
  
  for (k in 1:max_size) {
    subsets <- c(subsets, combn(predictors, k, simplify = FALSE))
  }
  
  return(subsets)
}

all_subsets <- generate_subsets(P0, 7)

cat("Total number of subsets:", length(all_subsets), "\n")

cat("Example subsets:\n")
print(head(all_subsets, 5))


#5
generate_subsets <- function(predictors, max_size) {
  subsets <- list()
  for (k in 1:max_size) {
    subsets <- c(subsets, combn(predictors, k, simplify = FALSE))
  }
  return(subsets)
}

compute_cp <- function(model, sigma_squared, n) {
  p <- length(coef(model)) # Number of predictors + intercept
  RSS <- sum(residuals(model)^2) # Residual sum of squares
  Cp <- RSS / sigma_squared - (n - 2 * p)
  return(Cp)
}

all_subsets <- generate_subsets(P0, 7)

results <- data.frame(
  Subset = character(0),
  TrainingError = numeric(0),
  Cp = numeric(0),
  TestError = numeric(0)
)

sigma_squared <- var(Z1[, T1]) # Variance of the target variable (baseline)
n_train <- nrow(Z1)

for (subset in all_subsets) {
  X_train <- Z1[, subset]
  y_train <- Z1[, T1]
  X_test <- Z2[, subset]
  y_test <- Z2[, T1]
  
  model <- lm(y_train ~ ., data = as.data.frame(X_train))
  
  y_train_pred <- predict(model, newdata = as.data.frame(X_train))
  training_error <- mean((y_train - y_train_pred)^2)
  
  Cp <- compute_cp(model, sigma_squared, n_train)
  
  y_test_pred <- predict(model, newdata = as.data.frame(X_test))
  test_error <- mean((y_test - y_test_pred)^2)
  
  results <- rbind(
    results,
    data.frame(
      Subset = paste(subset, collapse = ", "),
      TrainingError = training_error,
      Cp = Cp,
      TestError = test_error
    )
  )
}

results <- results[order(results$TestError), ]

head(results, 10)


#6
results$Subset <- factor(results$Subset, levels = results$Subset)

ggplot(results, aes(x = Subset)) +
  geom_bar(aes(y = TrainingError, fill = "Training Error"), stat = "identity", position = "dodge", color = "black") +
  labs(title = "Training Errors of Regression Models", x = "Predictor Subsets", y = "Training Error") +
  theme(axis.text.x = element_text(angle = 45, hjust = 1), legend.position = "none") +
  scale_fill_manual(values = "skyblue")

ggplot(results, aes(x = Subset)) +
  geom_bar(aes(y = Cp, fill = "Cp"), stat = "identity", position = "dodge", color = "black") +
  labs(title = "Mallow's Cp of Regression Models", x = "Predictor Subsets", y = "Cp") +
  theme(axis.text.x = element_text(angle = 45, hjust = 1), legend.position = "none") +
  scale_fill_manual(values = "orange")

ggplot(results, aes(x = Subset)) +
  geom_bar(aes(y = TestError, fill = "Test Error"), stat = "identity", position = "dodge", color = "black") +
  labs(title = "Test Errors of Regression Models", x = "Predictor Subsets", y = "Test Error") +
  theme(axis.text.x = element_text(angle = 45, hjust = 1), legend.position = "none") +
  scale_fill_manual(values = "green")


#7
best_model <- results[which.min(results$TestError), ]

cat("Best subset of predictors:", best_model$Subset, "\n")
cat("Test Error (MSE):", best_model$TestError, "\n")
cat("Training Error (MSE):", best_model$TrainingError, "\n")
cat("Mallow's Cp:", best_model$Cp, "\n")



