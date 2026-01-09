curve(-exp(-x^2),-8,8, xlab = expression(theta) ,ylab="",cex.lab = 2.0, 
      main = expression( f(theta)   == -exp(-theta^2)), cex.main =2.0)

curve(-exp(-x^2),-8,-3,add=T,col=2,lwd=5)
curve(-exp(-x^2),3,8,add=T,col=2,lwd=5)

library(ggplot2)
library(reshape2)
library(gridExtra)



#############################################################################################################
# normalizing the gradients

# define the function to minimize
f <- function(x) 0.01*(x[1]- 5/2)^2 + 2*(x[2]-5/2)^2

f_grad <- function(x) return(c(2*0.01*(x[1]- 5/2), 4*(x[2]-5/2)))

foo <- function(x, y) {
  4 * (x - 2.5)^2 + 2 * (y - 2.5)^2
}


f <- function(x) 4*(x[1]- 5/2)^2 + 2*(x[2]-5/2)^2

f_grad <- function(x) return(c(2*4*(x[1]- 5/2), 4*(x[2]-5/2)))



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
x0 <- c(-2.5,-2.5)

# set the learning rate (step size)
learning_rate <- 1/10

# set the maximum number of iterations
max_iterations <- 2

# initialize the iteration counter and the previous value of x
i <- 0
x_prev <- x0

x_vals <- x0
  

# perform gradient descent
while (i < max_iterations) {
  # calculate the gradient of the function at x_prev
  gradient <- f_grad(x_prev)
  
  # update x using the gradient and learning rate
   
  
  if(norm(gradient,"2")!=0){
    #x <- x_prev - learning_rate * gradient/(norm(gradient,"2"))
    
    x <- x_prev - learning_rate * gradient
  }
  else{
    x <- x_prev
  }
  
  x_vals = rbind(x_vals,x)
  
  gradient <- f_grad(x)
  
  
  # calculate the change in x
  dx <- norm(x - x_prev,"2")
  
  # print the current iteration and x value
  cat("GD Iteration", i, " with theta =", x, "\n")
  print("")
  
  # stop if the change in x is below a certain threshold
  if (dx < 1e-6) {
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




#############################################################################################################
#############################################################################################################
# Nesterov
#############################################################################################################
#############################################################################################################



# set the initial guess for the minimum
x0 <- c(-2.5,-2.5)

# set the learning rate (step size)
learning_rate <- 0.1



# set the velocity rate  
alpha         <- (sqrt(200)-1)/(sqrt(200)+1)
alpha = 0.5

# set the maximum number of iterations
max_iterations <- 2

# initialize the iteration counter and the previous value of x
i <- 0
x_prev <- x0
v_prev <- c(2,2)



# perform gradient descent
while (i < max_iterations) {
  # calculate the gradient of the function at x_prev
  gradient <- f_grad(x_prev + alpha*v_prev)
  
  # update x using the gradient and learning rate
  
  if(norm(gradient,"2")!=0){ 
    v <- alpha*v_prev - learning_rate * gradient
    #v <- alpha*v_prev - learning_rate * gradient/(norm(gradient,"2"))
    
    x <- x_prev + v
  }
  else{
    x <- x_prev + alpha*v_prev
  }
  
  x_vals = rbind(x_vals,x)
  
  gradient <- f_grad(x)
  
  
  # calculate the change in x
  dx <- norm(x - x_prev,"2")
  
  # print the current iteration and x value
  cat("GD Iteration", i, " with theta =", x, "\n")
  print("")
  
  # stop if the change in x is below a certain threshold
  if (dx < 1e-6) {
    cat("Converged in", i, "iterations.\n")
    break
  }
  
  # update the iteration counter and x_prev
  i <- i + 1
  x_prev <- x 
  v_prev <- v
  
  
  
}




#############################################################################################################
#############################################################################################################
# Heavy-ball
#############################################################################################################
#############################################################################################################



# set the initial guess for the minimum
x0 <- c(-2.5,-2.5)

# set the learning rate (step size)
learning_rate <- 0.1



# set the velocity rate  
alpha         <- (sqrt(200)-1)/(sqrt(200)+1)
alpha = 0.5

# set the maximum number of iterations
max_iterations <- 2

# initialize the iteration counter and the previous value of x
i <- 0
x_prev <- x0
v_prev <- c(2,2)



# perform gradient descent
while (i < max_iterations) {
  # calculate the gradient of the function at x_prev
  gradient <- f_grad(x_prev)
  
  print("Gradient:")
  print(gradient)
  # update x using the gradient and learning rate
  
  if(norm(gradient,"2")!=0){ 
    v <- alpha*v_prev - learning_rate * gradient
    x <- x_prev + v
  }
  else{
    x <- x_prev + alpha*v_prev
  }
  
  x_vals = rbind(x_vals,x)
  
  gradient <- f_grad(x)
  
  
  # calculate the change in x
  dx <- norm(x - x_prev,"2")
  
  cat("v Iteration", i, " with theta =", v, "\n")
  print("")
  
  # print the current iteration and x value
  cat("GD Iteration", i, " with theta =", x, "\n")
  print("")
  
  # stop if the change in x is below a certain threshold
  if (dx < 1e-6) {
    cat("Converged in", i, "iterations.\n")
    break
  }
  
  # update the iteration counter and x_prev
  i <- i + 1
  x_prev <- x 
  v_prev <- v
  
  
  
}


#############################################################################################################
# hypergradient  

# define the function to minimize
f <- function(x) 0.01*(x[1]- 5/2)^2 + 2*(x[2]-5/2)^2

f_grad <- function(x) return(c(2*0.01*(x[1]- 5/2), 4*(x[2]-5/2)))

foo <- function(x, y) {
  0.01 * (x - 2.5)^2 + 2 * (y - 2.5)^2
}


x <- seq(-12.5, 17.5, by = 0.05)
y <- seq(-2.5, 7.5, by = 0.05)


df   <- expand.grid(x = x, y = y)
df$z <- with(df, foo(x, y))

ggplot(df, aes(x = x, y = y, z = z)) +
  geom_contour(binwidth = 1) +   
  xlab(expression(theta[1])) +
  ylab(expression(theta[2])) +
  theme_bw()


# set the initial guess for the minimum
x0 <- c(-2.5,-2.5)

# set the learning rate (step size)
learning_rate       <- 1/4
hyper_learning_rate <- 1/4

# set the maximum number of iterations
max_iterations <- 100

# initialize the iteration counter and the previous value of x
i <- 0
x_prev <- x0
x_vals <- x0

prev_gradient <- f_grad(x_prev)

# perform hypergradient descent
while (i < max_iterations) {
  
  gradient <- f_grad(x_prev)
  
  if(norm(gradient,"2")!=0){
    x <- x_prev - learning_rate * gradient
  }
  else{
    x <- x_prev
  }
  learning_rate <- learning_rate + hyper_learning_rate/norm(gradient,"2")^2* f_grad(x) %*% gradient
  
  x_vals = rbind(x_vals,x)
  
  
  # calculate the change in x
  dx <- norm(x - x_prev,"2")
  
  # print the current iteration and x value
  cat("GD Iteration", i, " with theta =", x, " and learning_rate = ", learning_rate,  "\n")
  print("")
  
  # stop if the change in x is below a certain threshold
  if (dx < 1e-6) {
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
  ylab(expression(theta[2])) +
  theme_bw() 



