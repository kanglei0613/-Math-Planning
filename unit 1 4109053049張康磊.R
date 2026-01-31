library(MASS)
rm(list=ls())

#1
a1<-1:6
A<-matrix(a1,2,3)
A
b1<-6:1
B<-matrix(b1,2,3,byrow=T)
B
X1=rbind(A,B)
X1
colMeans(X1)#column means of X1
X2<-t(A) %*% A
diag(X2) #diagonal elements of X2


#2
install.packages("pracma")
library(pracma)
Ab <- matrix(c(3, -4, 2, -9, 
              -4, 4, 10, 32, 
              -1, 2, -7, -7), nrow = 3, byrow = TRUE)
rref_Ab <- rref(Ab)
print(rref_Ab)
#doesn't exist


#3
x1<-1:7
x2<-letters[1:7]
X<-data.frame(x1,x2)
X
X$x3<-LETTERS[1:7]
X


#4
f<-function(x){
	y = x^2 * sin(x) + x
	return(y)
}
g<-function(x){
	y = exp(-0.5 * x^2)
	return(y)
}
class(f)
x<-seq(-3,3,by=0.1)

windows(h=8,w=16)
par(mfcol=c(1,2))
curve(f,-3,3)
curve(g,-3,3)


#5
set.seed(123)
a<-1:100
sam<-sample(c(-1,1),size=100,prob=c(0.3,0.7),replace=TRUE)
sum(sam)