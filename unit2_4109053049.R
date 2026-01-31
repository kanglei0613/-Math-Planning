install.packages("tidyverse") 
library(tidyverse)
library(caret)
library(grndata)          
 
# Data
Z0 <- toy.data[, c("G9", "G0")]
Z1 <- slice(Z0, 1:50)
Z2 <- slice(Z0, -(1:50))
# Training data:
x1 <- Z1$G0; y1 <- Z1$G9 
# Test data:
x2 <- Z2$G0; y2 <- Z2$G9 
 
# The following steps, repeating those from 
# homework unit 1, fit a Fourier regression 
# model with nb = 5 Fourier basis functions
# to (x1, y1) and evaluate the fitted 
# model on (x2, y2). 

1.
rg <- range(c(x1, x2))

nb <- 5  

fourier_basis <- function(x, nb, rg) {
  x_scaled <- (x - rg[1]) / (rg[2] - rg[1]) # Scale x between [0,1]
  basis <- matrix(NA, nrow = length(x), ncol = 2 * nb)
  
  for (i in 1:nb) {
    basis[, (2 * i - 1)] <- sin(2 * pi * i * x_scaled)
    basis[, (2 * i)] <- cos(2 * pi * i * x_scaled)
  }
  
  return(as.data.frame(basis))
}

X_train <- fourier_basis(x1, nb, rg)
colnames(X_train) <- paste0("B", 1:(2 * nb))

model <- lm(y1 ~ ., data = X_train)

X_test <- fourier_basis(x2, nb, rg)
colnames(X_test) <- paste0("B", 1:(2 * nb))

y_pred <- predict(model, newdata = X_test)

mse <- mean((y_pred - y2)^2)
cat("Mean Squared Error on test data:", mse, "\n")

ggplot() +
  geom_point(aes(x = x1, y = y1), color = "blue", alpha = 0.5) +
  geom_point(aes(x = x2, y = y2), color = "red", alpha = 0.5) +
  geom_line(aes(x = x2, y = y_pred), color = "black", size = 1) +
  labs(title = "Fourier Regression Fit", x = "G0", y = "G9") +
  theme_minimal()

2.
install.packages("fda")
library(fda)

nb.2 <- 5 
pe.2 <- diff(rg)  

fourier_basis_fd <- create.fourier.basis(rangeval = rg, nbasis = nb.2, period = pe.2)

print(fourier_basis_fd)

bf.fourier <- create.fourier.basis(
  rangeval = rg, 
  nbasis   = nb.2, 
  period   = pe.2        
)

print(bf.fourier$names)

plot(bf.fourier, main = "Fourier Basis Functions")


3.
F1 <- eval.basis(x1, bf.fourier)  
F2 <- eval.basis(x2, bf.fourier)   

F1
F2


4.
res.tr <- caret::train(
  x = F1,
  y = y1,
  method = "lm",
  trControl = trainControl(method = "none") 
)

fit.lm <- res.tr$finalModel

bb <- fit.lm$coefficients

print(bb)


5.
bb <- matrix(bb, nrow = length(bb), ncol = 1)

fd.fourier <- fd(coefs = bb, basisobj = bf.fourier)

print(class(fd.fourier))  

plot(fd.fourier, ylim = c(0.5, 1.5),
     main = "Regression curve fitted to (x1, y1)")

points(x1, y1, pch = 20, col = "red", cex = 1.5) 
points(x2, y2, pch = 20, col = "blue", cex = 1.5)


6.
fd.fourier <- fd(coefs = bb, basisobj = bf.fourier)

pf.fourier <- function(x){
  py <- eval.fd(x, fd.fourier)[,1]  
  return(py)
}

py1 <- pf.fourier(x1) 
err.1 <- mean((py1 - y1)^2)  
print(paste("Training error:", err.1)) 

py2 <- pf.fourier(x2) 
err.2 <- mean((py2 - y2)^2) 
print(paste("Test error:", err.2))


1.

