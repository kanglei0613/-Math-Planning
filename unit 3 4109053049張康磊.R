library(MASS)
rm(list=ls())
# You may need other packages first:
install.packages(c('terra','mapview','sf','stars','caret','mapedit','devtools',"dplyr","fields","leafem","leafsync","lwgeom","BiocManager","git2r","exactextractr"))
BiocManager::install("EBImage")

# FIELDimageR:
devtools::install_github("OpenDroneMap/FIELDimageR")
devtools::install_github("filipematias23/FIELDimageR.Extra")


#1
A=as.matrix(iris[1:2,1:4])
a1<-svd(A)
d1<-a1$d
U<-a1$u
V<-a1$v
U%*%diag(d1)%*%t(V)-A
t(U) %*% U
t(V) %*% V


#2
G<-t(A) %*% A
det(G)
solve(G)
ginv(G)


#3
all(G==t(G))
all(eigen(G)$values>=0)
#true
I<-diag(4)
G1<-G+0.01*I
all(G==t(G1))
all(eigen(G1)$values>=0)
#false


#4
p1<-5
H<-Matrix::Hilbert(p1)
H<-as.matrix(H)
BD<-as.matrix(Matrix::bdiag(H,H,H))
all(BD==t(BD))
all(eigen(BD)$values>=0)
#true
fields::image.plot(t(BD)[,ncol(BD):1])