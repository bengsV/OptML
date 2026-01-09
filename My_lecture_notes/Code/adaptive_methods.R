# Function to optimize
foo <- function(x, y) {
  0.01 * (x - 2.5)^2 + 2 * (y - 2.5)^2
}

# Adam optimizer implementation
adam_optimizer <- function(x_init, y_init, learning_rate = 0.1, beta1 = 0.9, beta2 = 0.999, epsilon = 1e-8, max_iter = 100) {
  # Initialize variables
  m <- c(0, 0)  # First moment estimate
  v <- c(0, 0)  # Second raw moment estimate
  t <- 0        # Iteration counter
  
  # Initialize parameters
  x <- x_init
  y <- y_init
  theta_vals <- c(x_init,y_init)
  
  while (t < max_iter) {
    t <- t + 1
    
    # Compute gradient
    dx <- 0.02 * (x - 2.5)
    dy <- 4 * (y - 2.5)
    
    # Update biased first moment estimate
    m <- beta1 * m + (1 - beta1) * c(dx, dy)
    
    # Update biased second raw moment estimate
    v <- beta2 * v + (1 - beta2) * c(dx^2, dy^2)
    
    # Compute bias-corrected first and second moment estimates
    if(beta1 != 1){
    m_hat <- m / (1 - beta1^t)
    }
    else{
      m_hat <- m
    }
    
    v_hat <- v / (1 - beta2^t)
    
    # Update parameters
    x <- x - (learning_rate / (sqrt(v_hat[1]) + epsilon)) * m_hat[1]
    y <- y - (learning_rate / (sqrt(v_hat[2]) + epsilon)) * m_hat[2]
    
    # Print current iteration and parameter values
    cat("Iteration:", t, "  x:", x, "  y:", y, "\n")
    
    theta_vals <- rbind(theta_vals,c(x,y))
  }
  
  # Return final parameter values
  return(theta_vals)
}


# Lion optimizer implementation
lion_optimizer <- function(x_init, y_init, learning_rate = 0.1, beta1 = 0.9, beta2 = 0.9, lambda = 0.1, max_iter = 100) {
  # Initialize variables
  m <- c(0, 0)  # First moment estimate
  ct <- c(0, 0)  # First moment estimate
  t <- 0        # Iteration counter
  
  # Initialize parameters
  x <- x_init
  y <- y_init
  theta_vals <- c(x_init,y_init)
  
  while (t < max_iter) {
    t <- t + 1
    
    # Compute gradient
    dx <- 0.02 * (x - 2.5)
    dy <- 4 * (y - 2.5)
    
    
    # Update biased first moment estimate
    ct <- beta1 * m + (1 - beta1) * c(dx, dy)
    

    # Update parameters
    x <- x - learning_rate * (sign(ct[1]) + lambda*  x)
    y <- y - learning_rate * (sign(ct[2]) + lambda*  y)
    
    
    # Update biased first moment estimate
    m <- beta2 * m + (1 - beta2) * c(dx, dy)
    
    # Print current iteration and parameter values
    cat("Iteration:", t, "  x:", x, "  y:", y, "\n")
    
    theta_vals <- rbind(theta_vals,c(x,y))
  }
  
  # Return final parameter values
  return(theta_vals)
}



# RMSProp optimizer implementation
rmsprop_optimizer <- function(x_init, y_init, learning_rate = 0.1, beta2 = 0.999, epsilon = 1e-8, max_iter = 100) {
  # Initialize variables
  m <- c(0, 0)  # First moment estimate
  v <- c(0, 0)  # Second raw moment estimate
  t <- 0        # Iteration counter
  
  # Initialize parameters
  x <- x_init
  y <- y_init
  
  theta_vals <- c(x_init,y_init)
  
  while (t < max_iter) {
    t <- t + 1
    
    # Compute gradient
    dx <- 0.02 * (x - 2.5)
    dy <- 4 * (y - 2.5)
    
    
    # Update biased second raw moment estimate
    v <- beta2 * v + (1 - beta2) * c(dx^2, dy^2)
    

    # Update parameters
    x <- x - (learning_rate / (sqrt(v[1]) + epsilon)) * dx
    y <- y - (learning_rate / (sqrt(v[2]) + epsilon)) * dy
    
    print(sqrt(v[1]))
    print(sqrt(v[2]))
    
    theta_vals <- rbind(theta_vals,c(x,y))
    
    # Print current iteration and parameter values
    cat("Iteration:", t, "  x:", x, "  y:", y, "\n")
  }
  
  # Return final parameter values
  return(theta_vals)
}



# Function to optimize
foo <- function(x, y) {
  0.01 * (x - 2.5)^2 + 2 * (y - 2.5)^2
}

# Adagrad optimizer implementation
adagrad_optimizer <- function(x_init, y_init, learning_rate = 0.1, epsilon = 1e-8, max_iter = 100) {
  # Initialize variables
  G <- c(0, 0)  # Accumulated squared gradients
  t <- 0        # Iteration counter
  theta_vals <- c(x_init,y_init)
  
  # Initialize parameters
  x <- x_init
  y <- y_init
  
  while (t < max_iter) {
    t <- t + 1
    
    # Compute gradient
    dx <- 0.02 * (x - 2.5)
    dy <- 4 * (y - 2.5)
    
    # Accumulate squared gradients
    G <- G + c(dx^2, dy^2)
    
    # Update parameters
    x <- x - (learning_rate / (sqrt(G[1]) + epsilon)) * dx
    y <- y - (learning_rate / (sqrt(G[2]) + epsilon)) * dy
    
    
    theta_vals <- rbind(theta_vals,c(x,y))
    
    # Print current iteration and parameter values
    cat("Iteration:", t, "  x:", x, " learning rate: ", (learning_rate / (sqrt(G[1]) + epsilon)),  "  y:", y, " learning rate: ", (learning_rate / (sqrt(G[2]) + epsilon)),   "\n")
  }
  
  # Return final parameter values
  return(theta_vals)
}




# Example usage adagrad
x_vals <- adagrad_optimizer(-2.5, -2.5, learning_rate = 0.25, max_iter = 2, epsilon = 0)


# RMSprop
x_vals <- rmsprop_optimizer(-2.5, -2.5, beta2 = 0.9, learning_rate = 0.25, max_iter = 2 , epsilon = 0)


# Adam
x_vals <-adam_optimizer(-2.5, -2.5, learning_rate = 0.25, max_iter = 24)

# Lion
x_vals <-lion_optimizer(-2.5, -2.5, learning_rate = 0.25, max_iter = 24)


x <- seq(-12.5, 17.5, by = 0.05)
y <- seq(-2.5, 7.5, by = 0.05)


df <- expand.grid(x = x, y = y)
df$z <- with(df, foo(x, y))

ggplot() +
  stat_contour(data = df, aes(x = x, y = y, z = z)) +
  geom_contour(binwidth = 1) +   
  xlab(expression(theta[1])) +
  geom_point(data = data.frame(theta1 = x_vals[,1], theta2 = x_vals[,2]), aes(x = theta1, y = theta2), colour = "green", size = 3) +
  geom_point(data = data.frame(theta1_star = 2.5, theta2_star = 2.5), aes(x = theta1_star, y = theta2_star), colour = "red", size = 3, shape = 8) +
  ylab(expression(theta[2])) +
  theme_bw() 



