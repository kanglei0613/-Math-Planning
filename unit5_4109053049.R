library(tidyverse)
library(lattice)
library(dplyr)
library(caret)
library(fda)   
library(grndata)          
 
# Data
D0 <- gnw2000.data[1:500, ] |> log()
T  <- "YGL035C"   # Target variable 
P  <- "YGL209W"   # Predictor variable

1.
T <- "column_name1"
P <- "column_name2"
Z0 <- D0 %>% select(T, P)

head(Z0)


2.
set.seed(1)

n <- nrow(Z0)

train_index <- sample(1:n, size = floor(0.7 * n))

Z1 <- Z0[train_index, ]  # Training set (70%)
Z2 <- Z0[-train_index, ] # Testing set (30%)

head(Z1)
head(Z2)


3.
D0 <- gnw2000.data[1:500, ] |> log()

T  <- "YGL035C"  
P  <- "YGL209W"   
Z0 <- D0[, c(T, P)]  

set.seed(1) 
n <- nrow(Z0)  
train_index <- sample(1:n, size = floor(0.7 * n))  

Z1 <- Z0[train_index, ]  
Z2 <- Z0[-train_index, ] 

Y1 <- Z1[[T]]  
X1 <- Z1[[P]]  

Y2 <- Z2[[T]] 
X2 <- Z2[[P]] 

head(Z0)  
head(Z1)  
head(Z2)  
head(Y1) 
head(X1)  
head(Y2)  
head(X2)  


4.
X1[is.infinite(X1)] <- NA

X1_mean <- mean(X1, na.rm = TRUE)
X1_sd   <- sd(X1, na.rm = TRUE)

if (is.na(X1_sd) || X1_sd == 0) {
  X1_std <- X1 - X1_mean  
  X2_std <- X2 - X1_mean  
} else {
  X1_std <- (X1 - X1_mean) / X1_sd
  X2_std <- (X2 - X1_mean) / X1_sd
}

head(X1_std)
head(X2_std)


