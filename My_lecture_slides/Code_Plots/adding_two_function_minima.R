curve((x-2)^2,-8,8, xlab = expression(theta) ,ylab="",ylim=c(0,40),cex.lab = 2.0)
curve((x+2)^2,-13,13,add=T,col=2)
curve((x+2)^2+(x-2)^2,-13,13,add=T,col=3)

legend("topright", legend = c(expression(g(theta)), expression(h(theta)), expression(f(theta))),
       col = c("black", "red", "green"), lwd = 1, bg = "white",cex = 2.0)
  