# define the function to minimize
f <- function(x) x^2 + 5*sin(x)

f_grad <- function(x) 2*x + 5*cos(x)

# plot the function
x <- seq(-4, 10, length.out = 100)
plot(x, f(x), type = "l", xlab = expression(theta), ylab = expression(f(theta)), main = expression( f(theta)   == theta^2 + 5 * sin(theta) ))
# set the initial guess for the minimum
x0 <- 10

# set the learning rate (step size)
learning_rate <- 0.25

# set the maximum number of iterations
max_iterations <- 5

# initialize the iteration counter and the previous value of x
i <- 0
x_prev <- x0

# perform gradient descent
while (i < max_iterations) {
  # calculate the gradient of the function at x_prev
  gradient <- f_grad(x_prev)
  
  # update x using the gradient and learning rate
  x <- x_prev - learning_rate * gradient
  
  
  # draw an arrow for the gradient
  arrows(x+learning_rate, f(x)+learning_rate*gradient, x-learning_rate, f(x)-learning_rate*gradient, length = 0.1, col = "blue")
  
  # calculate the change in x
  dx <- abs(x - x_prev)
  
  # print the current iteration and x value
  cat("Iteration", i, "x =", x, "\n")
  
  # stop if the change in x is below a certain threshold
  if (dx < 1e-6) {
    cat("Converged in", i, "iterations.\n")
    break
  }
  
  # update the iteration counter and x_prev
  i <- i + 1
  x_prev <- x
  
  
  # plot the results
  points(x, f(x), col = "red", pty  = 2)
  
  
  
  
  
  # plot the final result
  text(x, f(x)+5,  labels=bquote(theta[.(i)]))
  
}

#abline(v=-1.110511)


#############################################################################################################


# define the function to minimize
f <- function(x) x^2 + 5*sin(x)

f_grad <- function(x) 2*x + 5*cos(x)

# plot the function
x <- seq(-4, 4, length.out = 100)
plot(x, f(x), type = "l", xlab = expression(theta), ylab = expression(f(theta)), main = expression( f(theta)   == theta^2 + 5 * sin(theta) ))
# set the initial guess for the minimum
x0 <- 10

# set the learning rate (step size)
learning_rate <- 1

# set the maximum number of iterations
max_iterations <- 5

# initialize the iteration counter and the previous value of x
i <- 0
x_prev <- x0

# Armijo rule

armijo <- function(f,f_grad,thetat,gamma,sigma,beta){
  i = 1
  cat("Armijo rule iteration", i , "\n")
  cat("gamma is =", gamma,  "\n")
  cat("f(thetat - gamma*grad^2) =", f(thetat- gamma * f_grad(thetat)), "\n")
  cat("f(thetat) - sigma * gamma *(f_grad(thetat))^2 =", f(thetat) - sigma * gamma *(f_grad(thetat))^2, "\n")
  
  while ( f(thetat- gamma * f_grad(thetat)) > f(thetat) - sigma * gamma *(f_grad(thetat))^2){
    # print the current iteration and x value
    cat("Armijo rule iteration", i , "\n")
    cat("f(thetat - gamma*grad) =", f(thetat- gamma * f_grad(thetat)), "\n")
    cat("f(thetat) - sigma * gamma *(f_grad(thetat))^2 =", f(thetat) - sigma * gamma *(f_grad(thetat))^2, "\n")
    gamma <- gamma*beta
    i <- i + 1
  }
  

  cat("returning gamma =", gamma,  "\n")  
  cat("f(thetat - gamma*grad) =", f(thetat- gamma * f_grad(thetat)), "\n")
  cat("f(thetat) - sigma * gamma *(f_grad(thetat))^2 =", f(thetat) - sigma * gamma *(f_grad(thetat))^2, "\n")
  
  return (gamma)
}

# perform gradient descent
while (i < max_iterations) {
  # calculate the gradient of the function at x_prev
  gradient <- f_grad(x_prev)
  
  # update x using the gradient and learning rate
  
  learning_rate = armijo(f,f_grad,thetat=x_prev,gamma=0.5, sigma=0.5, beta= 0.5)
  
  x <- x_prev - learning_rate * gradient
  
  if(x< - 4){
    
    x <- -4
  }
  if(x > 7){
    x <- 7
  }
  
  
  # draw an arrow for the gradient
  arrows(x+learning_rate, f(x)+learning_rate*gradient, x-learning_rate, f(x)-learning_rate*gradient, length = 0.1, col = "blue")
  
  # calculate the change in x
  dx <- abs(x - x_prev)
  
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
  
  
  # plot the results
  points(x, f(x), col = "red", pty  = 2)
  
  
  
  
  
  # plot the final result
  text(x, f(x)+5,  labels=bquote(theta[.(i)]))
  
}

#abline(v=-1.110511)





#############################################################################################################


# define the function to minimize
f <- function(x) x^2 + 5*sin(x)

f_grad <- function(x) 2*x + 5*cos(x)

# plot the function
x <- seq(-4, 10.5, length.out = 100)
plot(x, f(x), type = "l", xlab = expression(theta), ylab = expression(f(theta)), main = expression( f(theta)   == theta^2 + 5 * sin(theta) ))
# set the initial guess for the minimum
x0 <- 10

# set the learning rate (step size)
learning_rate <- 0.5

# set the maximum number of iterations
max_iterations <- 5

# initialize the iteration counter and the previous value of x
i <- 0
x_prev <- x0


points(x_prev, f(x_prev), col = "red", pty  = 2)



# plot the final result
text(x_prev, f(x_prev)+0.5,  labels=bquote(theta[.(0)]))


# Armijo rule

armijo <- function(f,f_grad,thetat,gamma,sigma,beta){
  i = 1
  cat("Armijo rule iteration", i , "\n")
  cat("gamma is =", gamma,  "\n")
  cat("f(thetat - gamma*grad^2) =", f(thetat- gamma * f_grad(thetat)), "\n")
  cat("f(thetat) - sigma * gamma *(f_grad(thetat))^2 =", f(thetat) - sigma * gamma *(f_grad(thetat))^2, "\n")
  
  while ( f(thetat- gamma * f_grad(thetat)) > f(thetat) - sigma * gamma *(f_grad(thetat))^2){
    # print the current iteration and x value
    cat("Armijo rule iteration", i , "\n")
    cat("f(thetat - gamma*grad) =", f(thetat- gamma * f_grad(thetat)), "\n")
    cat("f(thetat) - sigma * gamma *(f_grad(thetat))^2 =", f(thetat) - sigma * gamma *(f_grad(thetat))^2, "\n")
    gamma <- gamma*beta
    i <- i + 1
  }
  
  
  cat("returning gamma =", gamma,  "\n")  
  cat("f(thetat - gamma*grad) =", f(thetat- gamma * f_grad(thetat)), "\n")
  cat("f(thetat) - sigma * gamma *(f_grad(thetat))^2 =", f(thetat) - sigma * gamma *(f_grad(thetat))^2, "\n")
  
  return (gamma)
}

# perform gradient descent
while (i < max_iterations) {
  # calculate the gradient of the function at x_prev
  gradient <- f_grad(x_prev)
  
  # update x using the gradient and learning rate
  
  learning_rate = armijo(f,f_grad,thetat=x_prev,gamma=0.5, sigma=0.5, beta= 0.5)
  
  x <- x_prev - learning_rate * gradient
  
  if(x< - 4){
    
    x <- -4
  }
  if(x > 7){
    x <- 7
  }
  
  gradient <- f_grad(x)
  
  
  
  # plot the results
  points(x, f(x), col = "red", pty  = 2)
  
  

  # plot the final result
  text(x, f(x)+0.5,  labels=bquote(theta[.(i+1)]))
  
  
  # draw an arrow for the gradient
  arrows(x+learning_rate, f(x)+learning_rate*gradient, x-learning_rate, f(x)-learning_rate*gradient, length = 0.1, col = "blue")
  
  # calculate the change in x
  dx <- abs(x - x_prev)
  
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

#abline(v=-1.110511)



