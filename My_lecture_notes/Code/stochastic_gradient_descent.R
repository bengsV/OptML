
library(ggplot2)
library(reshape2)
library(gridExtra)



#############################################################################################################
# Stochastic gradient descent 

# define the function to minimize
f <- function(x) 0.5*(0.01*(x[1]- 5/2)^2 + 2*(x[2]-5/2)^2)

f_grad <- function(x) return(0.5*c(2*0.01*(x[1]- 5/2), 4*(x[2]-5/2)))


foo <- function(x, y) {
  0.5*(0.01 * (x - 2.5)^2 + 2 * (y - 2.5)^2)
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
x0 <- c(-7/2,-4/2)

# set the learning rate (step size)
learning_rate <- 1/2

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
  
  
  j = sample(1:2,1)
  x <- x_prev - learning_rate/(i+1) * gradient[j] 
  
  x_vals = rbind(x_vals,x)
  
  gradient <- f_grad(x)
  
  
  # calculate the change in x
  dx <- norm(x - x_prev,"2")
  
  # print the current iteration and x value
  cat("GD Iteration", i, " with theta =", x, " Sampled: ", j, "\n")
  print("")
  
  # stop if the change in x is below a certain threshold
  #if (dx < 1e-12) {
  #  cat("Converged in", i, "iterations.\n")
  #  break
  #}
  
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


