library(MASS)
library(ggplot2)
rm(list=ls())
install.packages("mvtnorm")
library(mvtnorm)
library(Matrix)
# You may need other packages first:
install.packages(c('terra','mapview','sf','stars','caret','mapedit','devtools',"dplyr","fields","leafem","leafsync","lwgeom","BiocManager","git2r","exactextractr"))
BiocManager::install("EBImage")

# FIELDimageR:
devtools::install_github("OpenDroneMap/FIELDimageR")
devtools::install_github("filipematias23/FIELDimageR.Extra")


#1
Sig  <- as.matrix(Matrix::Hilbert(5))   # Hilbert matrix
p1  <- ncol(Sig)
set.seed(123)
mu  <- round(rnorm(p1, 0.5, 1), 2)
all(eigen(Sig)$values>0)


#2
mu <- round(rnorm(p1, 0.5, 1), 2)
Sig <- as.matrix(Matrix::Hilbert(5))
m.1 <- mu[c(2, 3)]
C.11 <- Sig[c(2, 3), c(2, 3)]
m.1
C.11


#3
m.1 <- mu[c(2, 3)]
C.11 <- Sig[c(2, 3), c(2, 3)]
C.11
x2_seq <- seq(m.1[1] - 3 * sqrt(C.11[1, 1]), m.1[1] + 3 * sqrt(C.11[1, 1]), length.out = 100)
x3_seq <- seq(m.1[2] - 3 * sqrt(C.11[2, 2]), m.1[2] + 3 * sqrt(C.11[2, 2]), length.out = 100)
grid <- expand.grid(X2 = x2_seq, X3 = x3_seq)
pdf_values <- apply(grid, 1, function(x) {
  mvtnorm::dmvnorm(x, mean = m.1, sigma = C.11)
})
pdf_matrix <- matrix(pdf_values, nrow = length(x2_seq), ncol = length(x3_seq))
contour(x2_seq, x3_seq, pdf_matrix, 
        main = "Marginal PDF of X.1 (X2, X3)",
        xlab = "X2", ylab = "X3",
        col = heat.colors(20), 
        lwd = 2)
filled.contour(x2_seq, x3_seq, pdf_matrix,
               main = "Marginal PDF of X.1 (X2, X3)",
               xlab = "X2", ylab = "X3",
               color.palette = heat.colors)


#4
Sig  <- as.matrix(Hilbert(5))
sigma11 <- Sig[1, 1]  # Variance of X1
sigma22 <- Sig[2, 2]  # Variance of X2
sigma33 <- Sig[3, 3]  # Variance of X3
sigma12 <- Sig[1, 2]  # Cov(X1, X2)
sigma13 <- Sig[1, 3]  # Cov(X1, X3)
sigma23 <- Sig[2, 3]  # Cov(X2, X3)
A <- matrix(c(sigma22, sigma23, sigma23, sigma33), nrow = 2)
b <- c(sigma12, sigma13)
V_conditional <- sigma11 - t(b) %*% solve(A) %*% b
V_conditional



#5
Sig <- as.matrix(Hilbert(5))
p1 <- ncol(Sig)
set.seed(123)
mu <- round(rnorm(p1, 0.5, 1), 2)
mu1 <- mu[1] 
mu2 <- mu[2:3] 
x2 <- c(1, 2) 
sigma12 <- Sig[1, 2:3] 
sigma22 <- Sig[2:3, 2:3] 
E_X1_given_X2 <- mu1 + sigma12 %*% solve(sigma22) %*% (x2 - mu2)
E_X1_given_X2


#6
Sig <- as.matrix(Hilbert(5))
p1 <- ncol(Sig)
set.seed(123)
mu <- round(rnorm(p1, 0.5, 1), 2)
mu1 <- mu[1]  # Mean of X1
mu2 <- mu[2:3]  # Means of X2 (X2 and X3)
x2 <- c(1, 2)  # Observed values for X2
sigma12 <- Sig[1, 2:3]  # Cov(X1, X2) (vector)
sigma22 <- Sig[2:3, 2:3]  # Cov(X2)
conditional_mean <- mu1 + sigma12 %*% solve(sigma22) %*% (x2 - mu2)
conditional_variance <- Sig[1, 1] - t(sigma12) %*% solve(sigma22) %*% sigma12
x1_values <- seq(conditional_mean - 3 * sqrt(conditional_variance), 
                 conditional_mean + 3 * sqrt(conditional_variance), 
                 length.out = 100)
pdf_values <- dnorm(x1_values, mean = conditional_mean, sd = sqrt(conditional_variance))
plot_data <- data.frame(X1 = x1_values, PDF = pdf_values)
ggplot(plot_data, aes(x = X1, y = PDF)) +
  geom_line(color = "blue") +
  labs(title = "Conditional PDF of X1 | X2 = (1, 2)",
       x = "X1",
       y = "Conditional PDF") +
  theme_minimal()