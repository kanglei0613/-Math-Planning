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
a

#1
Sig  <- as.matrix(Matrix::Hilbert(4))   
p0   <- ncol(Sig)
set.seed(123)
mu  <- round(rnorm(p0, 0.5, 1), 2)
N0<-100
set.seed(123)
Z0<-mvtnorm::rmvnorm(N0,mu,Sig)
colnames(Z0)<-paste0("g",1:p0)
Z0


#2
Z0_df <- as.data.frame(Z0)
colnames(Z0_df) <- paste0("g", 1:p0)
pairs(Z0_df, main = "Scatterplot Matrix of Generated Data")


#3
N1 <- 60
N2 <- N0 - N1
I1 <- 1:60
Z1 <- Z0[I1, ]  
Z1
Z2 <- Z0[-I1, ]
Z2


#4
T1 <- c("g1", "g2") 
P1 <- c("g3", "g4") 
Y1 <- as.matrix(Z1[, T1])  
X1 <- as.matrix(Z1[, P1])  
X1
Y1


#5
q1 <- ncol(Y1)     
p1 <- ncol(X1)     
b0 <- matrix(1:q1, ncol = 1)
B1 <- matrix(1:p1, nrow = p1, ncol = q1)
ones <- matrix(1, nrow = N1, ncol = 1)
pY1 <- ones %*% t(b0) + X1 %*% B1

E1 <- Y1 - pY1
E1


#6
RSS <- sum(E1^2) 
RSS