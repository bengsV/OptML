#install.packages("calculus")
library(calculus)

######################################################
library(pracma)

f <- function(x){
  sin(x)
} 

p0 <- f(1)             # Numerical coefficients 
p1 <- taylor(f = f, x0 = 1, n = 1)             # Numerical coefficients 
p2 <- taylor(f = f, x0 = 1, n = 2)             # Numerical coefficients 
p3 <- taylor(f = f, x0 = 1, n = 3)             # Numerical coefficients 
p4 <- taylor(f = f, x0 = 1, n = 4)             # Numerical coefficients 

# 0.1666667 0.5000000 1.0000000 1.0000000       # x^3/6 + x^2/2 + x + 1

par(mfrow=c(1,1))

xlim=6
ylim=3

curve(f,-xlim+1,xlim,ylim=c(-ylim,ylim), xlab = expression(theta), 
      ylab = expression(sin(theta)),main="Taylor approximation")
points(x = 1 , y = f(1))
curve(polyval(p0, x),-xlim,xlim,add=T,col=2)
curve(polyval(p1, x),-xlim,xlim,add=T,col=3)
curve(polyval(p2, x),-xlim,xlim,add=T,col=4)
curve(polyval(p3, x),-xlim,xlim,add=T,col=5)
curve(polyval(p4, x),-xlim,xlim,add=T,col=6)
legend(-5, 2, legend=c(expression(sin(theta) ),paste(0:4,"-th order")),
       col=1:6, lty=1, cex=0.8,box.lwd=2)
  
