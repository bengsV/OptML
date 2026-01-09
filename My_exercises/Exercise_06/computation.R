

vf <- Vectorize(f, SIMPLIFY = FALSE)


curve(-exp(-x^2),-8,8, xlab = expression(theta) ,ylab="",cex.lab = 2.0, 
      main = expression( f(theta)   == -exp(-theta^2)), cex.main =2.0)

curve(-exp(-x^2),-8,-3,add=T,col=2,lwd=5)
curve(-exp(-x^2),3,8,add=T,col=2,lwd=5)




#############################################################################################################



# define the function to minimize 
help_f <- function(x){
  
  if (x<1){
    return (25*x^2)
  }
  if (x>2){
    return (25*x^2-48*x+72)
  }
  
  return (x^2+48*x-24)
  
}

f <- Vectorize(help_f, SIMPLIFY = TRUE)

help_f_grad <- function(x){
  
  if (x<1){
    return (50*x)
  }
  if (x>2){
    return (50*x-48)
  }
  
  return (2*x+48)
  
}


f_grad <- Vectorize(help_f_grad, SIMPLIFY = TRUE)


# plot the function
x <- seq(-8, 8, length.out = 100)
plot(x, f(x), type = "l", ,ylab="",cex.lab = 2.0, 
     main = expression( f(theta)   == -exp(-theta^2)), cex.main =2.0)
# set the initial guess for the minimum
x0 <- 1

# set the learning rate (step size)
learning_rate <- 1/50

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
  
  #learning_rate = armijo(f,f_grad,thetat=x_prev,gamma=0.5, sigma=0.5, beta= 0.5)
  
  x <- x_prev - learning_rate * gradient
  
  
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





#############################################################################################################


# define the function to minimize
# define the function to minimize
help_f <- function(x){
  
  if (x<1){
    return (25*x^2)
  }
  if (x>2){
    return (25*x^2-48*x+72)
  }
  
  return (x^2+48*x-24)
  
}

f <- Vectorize(help_f, SIMPLIFY = TRUE)

help_f_grad <- function(x){
  
  if (x<1){
    return (50*x)
  }
  if (x>2){
    return (50*x-48)
  }
  
  return (2*x+48)
  
}


f_grad <- Vectorize(help_f_grad, SIMPLIFY = TRUE)

# plot the function
x <- seq(-8, 8, length.out = 100)
plot(x, f(x), type = "l", ,ylab="",cex.lab = 2.0, 
     main = expression( f(theta)   == -exp(-theta^2)), cex.main =2.0)
# set the initial guess for the minimum
x0 <- 3

# set the learning rate (step size)
learning_rate <- 1/50

# set the velocity rate  
alpha         <- 0.9

# set the maximum number of iterations
max_iterations <- 300

# initialize the iteration counter and the previous value of x
i <- 0
x_prev <- x0
v_prev <- 0


points(x_prev, f(x_prev), col = "red", pty  = 2)



# plot the final result
#text(x_prev, f(x_prev)+0.5,  labels=bquote(theta[.(0)]))


# perform gradient descent
while (i < max_iterations) {
  # calculate the gradient of the function at x_prev
  gradient <- f_grad(x_prev)
  
  # update x using the gradient and learning rate
  
  #learning_rate = armijo(f,f_grad,thetat=x_prev,gamma=0.5, sigma=0.5, beta= 0.5)
  v <- alpha*v_prev - learning_rate * gradient
  
  x <- x_prev + v
  
  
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
  v_prev <- v
  
  
  
}



#############################################################################################################
#############################################################################################################
# Nesterov
#############################################################################################################
#############################################################################################################


# define the function to minimize
# define the function to minimize
help_f <- function(x){
  
  if (x<1){
    return (25*x^2)
  }
  if (x>2){
    return (25*x^2-48*x+72)
  }
  
  return (x^2+48*x-24)
  
}

f <- Vectorize(help_f, SIMPLIFY = TRUE)

help_f_grad <- function(x){
  
  if (x<1){
    return (50*x)
  }
  if (x>2){
    return (50*x-48)
  }
  
  return (2*x+48)
  
}


f_grad <- Vectorize(help_f_grad, SIMPLIFY = TRUE)


# plot the function
x <- seq(-8, 8, length.out = 100)
plot(x, f(x), type = "l", ,ylab="",cex.lab = 2.0, 
     main = expression( f(theta)   == -exp(-theta^2)), cex.main =2.0)
# set the initial guess for the minimum
x0 <- 3

# set the learning rate (step size)
learning_rate <- 1/50

# set the velocity rate  
alpha         <- (sqrt(50/2)-1)/(sqrt(50/2)+1)

# set the maximum number of iterations
max_iterations <- 10

# initialize the iteration counter and the previous value of x
i <- 0
x_prev <- x0
v_prev <- 0
y_prev <- x_prev + alpha*(x_prev )


points(x_prev, f(x_prev), col = "red", pty  = 2)



# plot the final result
#text(x_prev, f(x_prev)+0.5,  labels=bquote(theta[.(0)]))


# perform gradient descent
while (i < max_iterations) {
  # calculate the gradient of the function at x_prev
  gradient <- f_grad(x_prev + alpha*v_prev)
  
  # update x using the gradient and learning rate
  
  #learning_rate = armijo(f,f_grad,thetat=x_prev,gamma=0.5, sigma=0.5, beta= 0.5)
  #v <- alpha*v_prev - learning_rate * gradient
  
  print(y_prev)
  x <- y_prev - learning_rate*f_grad(y_prev)
  
  y <- x + alpha*(x - x_prev)
  
  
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
  y_prev <- y
  
  
  
}


