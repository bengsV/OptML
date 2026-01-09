# Define the function
f <- function(x) (abs(x))
 
#text(line2user(line=mean(par('mar')[c(2, 4)]), side=2), 
#     line2user(line=2, side=3), "Lipschitz Continuous Function", xpd=NA, cex=2, font=2) 

# Plot the function
curve(f, from = -2, to = 2, n = 1000, xlab = expression(theta), 
      ylab = expression(f(theta)),ylim=c(-1,2),lty=2, 
      main = expression( f(theta)   == abs(theta) ))

abline(a=0,b=0)
abline(a=0,b=0.7,col=2)
abline(a=0,b=-0.4,col=3)