
library(ggplot2)
library(reshape2)
library(gridExtra)



#############################################################################################################
# Coordinate gradient descent with round-robin and individual optimal step size

# define the function to minimize
f <- function(x) 0.01*(x[1]- 5/2)^2 + 2*(x[2]-5/2)^2

f_grad <- function(x) return(c(2*0.01*(x[1]- 5/2), 4*(x[2]-5/2)))


d = 4

e = rep(1,d)

f <- function(x)  as.numeric(0.5 * t(x) %*%e%*%t(e)%*% x)
f_grad <- function(x) return(e%*%t(e)%*% x)

foo <- function(x, y) {
  f(c(x,y))
}

xstar = c(3,2,1,-6)
f(xstar)

x <- seq(-12.5, 17.5, by = 0.05)
y <- seq(-2.5, 7.5, by = 0.05)


df <- expand.grid(x = x, y = y)
df$z <- with(df, foo(x, y))

ggplot(df, aes(x = x, y = y, z = z)) +
  geom_contour(binwidth = 1) +   
  xlab(expression(theta[1])) +
  ylab(expression(theta[2])) +
  theme_bw()


# set the initial guess for the minimum
x0 <- round(runif(d,-10,10))

# set the learning rate (step size)
learning_rate <- c(1,1)

# set the maximum number of iterations
max_iterations <- 40

# initialize the iteration counter and the previous value of x
i <- 0
x_prev <- x0

x_vals <- x0


# perform gradient descent
while (i < max_iterations) {
  # calculate the gradient of the function at x_prev
  gradient <- f_grad(x_prev)
  
  # update x using the gradient and learning rate
  
  
  if( i %% 2 == 0 ){
    #x <- x_prev - learning_rate * gradient/(norm(gradient,"2"))
    
    x <- x_prev - learning_rate[1] * gradient[1] * c(1,0)
  }
  else{
    x <- x_prev - learning_rate[2] * gradient[2] * c(0,1)
  }
  
  x_vals = rbind(x_vals,x)
  
  gradient <- f_grad(x)
  
  
  # calculate the change in x
  dx <- norm(x - x_prev,"2")
  
  # print the current iteration and x value
  cat("GD Iteration", i, " with theta =", x, "\n")
  print("")
  
  # stop if the change in x is below a certain threshold
  if (dx < 1e-12) {
    cat("Converged in", i, "iterations.\n")
    break
  }
  
  # update the iteration counter and x_prev
  i <- i + 1
  x_prev <- x
  
  
}


ggplot() +
  stat_contour(data = df, aes(x = x, y = y, z = z)) +
  geom_contour(binwidth = 1) +   
  xlab(expression(theta[1])) +
  geom_point(data = data.frame(theta1 = x_vals[,1], theta2 = x_vals[,2]), aes(x = theta1, y = theta2), colour = "green", size = 3) +
  geom_point(data = data.frame(theta1_star = 2.5, theta2_star = 2.5), aes(x = theta1_star, y = theta2_star), colour = "red", size = 3, shape = 8) +
  ylab(expression(theta[2])) +
  theme_bw() 


