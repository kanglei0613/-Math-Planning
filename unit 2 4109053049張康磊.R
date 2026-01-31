library(MASS)
rm(list=ls())

#1
set.seed(123)
sam<-sample(c(0,1),size=100,prob=c(0.3,0.7),replace=TRUE)
mean<-mean(sam)
sd<-sd(sam)
mean
sd


#2
set.seed(123)
r1<-rnorm(n=100,mean=0.5,sd=0.5)
hist(r1,breaks=20)
boxplot(r1)


#3
f1<-function(x){
x1<-x[1]
x2<-x[2]
y=sin(x1^2+x2^2)
return(y)
}
x<-y<-seq(-1,1,0.05)
X<-as.matrix(expand.grid(x,y))
zz<-apply(X,1,f1)
Z<-matrix(zz,length(x),length(y))

image(x,y,Z)
contour(x,y,Z,nlevels=50,add=T)


#4
x0<-c(0.5,0.5)
res<-optim(par=x0,fn=f1,method="BFGS")
minp<-res$par
minp
res$value


#5
X<-iris[1:20,1:2]
names(X)<-c("y","x")
model <- lm(y ~ x, data = X)

coefficients <- coef(model)
b0_hat <- coefficients[1]  
b1_hat <- coefficients[2]  
b0_hat
b1_hat


#6
A1<-matrix(c(1,-1,-1,1),2,2)
a1<-eigen(A1)
ld<-a1$values
P<-a1$vectors
D<-diag(ld)
P%*%D%*%solve(P)-A1