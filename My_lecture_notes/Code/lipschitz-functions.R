# Define the function
f <- function(x) (exp(sqrt(abs(x))) + sin(2*x))

par(mfrow=c(2,2))
#text(line2user(line=mean(par('mar')[c(2, 4)]), side=2), 
#     line2user(line=2, side=3), "Lipschitz Continuous Function", xpd=NA, cex=2, font=2) 

# Plot the function
curve(f, from = 0, to = 5, n = 1000, xlab = expression(theta), ylab = expression(f(theta)))

abline(a=-2,b=8,col=2)
abline(a=8.4,b=-8,col=2)


# Plot the function
curve(f, from = 0, to = 5, n = 1000,xlab = expression(theta), ylab = expression(f(theta)))

abline(a=-10,b=8,col=2)
abline(a=16.8,b=-8,col=2)


# Plot the function
curve(f, from = 0, to = 5, n = 1000, xlab = expression(theta), ylab = expression(f(theta)))

abline(a=-18,b=8,col=2)
abline(a=27.8,b=-8,col=2)


# Plot the function
curve(f, from = 0, to = 5, n = 1000, xlab = expression(theta), ylab = expression(f(theta)))

abline(a=-24,b=8,col=2)
abline(a=40.8,b=-8,col=2)

###########################################################################################


# Define the function
f <- function(x) ( sqrt(abs(x))) 

par(mfrow=c(1,2))
#text(line2user(line=mean(par('mar')[c(2, 4)]), side=2), 
#     line2user(line=2, side=3), "Lipschitz Continuous Function", xpd=NA, cex=2, font=2) 

# Plot the function
curve(f, from = -1, to = 1, ylim=c(0,0.3), n = 50000, xlab = expression(theta), ylab = expression(f(theta)))

abline(a=0,b=8,col=2)
abline(a=0,b=-8,col=2)

# Plot the function
curve(f, from = -0.25, to = 0.25, ylim=c(0,0.3), n = 50000, xlab = expression(theta), ylab = expression(f(theta)))

abline(a=0,b=8,col=2)
abline(a=0,b=-8,col=2)


